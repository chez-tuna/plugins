#!tuna
(import (languages) (modes) (prog) (indentation) (editing) (syntax) (buffers) (document) (keys)
        (hooks) (options) (tables))

(tables:define-table keymap "Keys in Python buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on python:mode.")

(options:define-option def-block-scale 2 (lambda (v) (and (fixnum? v) (fx>= v 0)))
  "The steps a line inside a block header's brackets is indented past the header, when the opening bracket ends its line.")

(options:define-option block-paren-deeper? #f boolean?
  "Whether a line inside a block header's brackets, aligned after the opening bracket at the depth of the block's body, goes one step deeper.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Python")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar python
  (git "https://github.com/tree-sitter/tree-sitter-python" "293fdc02038ee2bf0e2e206711b69c90ac0d413f"))

(languages:define-language "python"
  (mode mode)
  (file-names "py" "pyi" "pyw" "SConstruct" "SConscript")
  (interpreters "python")
  (grammar python)
  (line-comments ("#"))
  (strings ("\"\"\"" "\"\"\"" (escape #\\))
           ("'''" "'''" (escape #\\))
           ("\"" "\"" (escape #\\) line-bound)
           ("'" "'" (escape #\\) line-bound))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_"))

(define (%step buffer) (buffers:with-buffer buffer (indentation:step)))

(define (%char doc p)
  (and (fx<= 0 p) (fx< p (document:length doc))
       (let ([t (document:token doc p)]) (and (char? t) t))))

(define (%blank? c) (and c (or (char=? c #\space) (char=? c #\tab))))

(define (%symbol-char? c) (and c (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_))))

(define (%line-end doc p)
  (let ([c (%char doc p)])
    (if (and c (not (char=? c #\newline))) (%line-end doc (fx+ p 1)) p)))

(define (%text-start doc line) (indentation:blanks-end doc (indentation:text-start doc line) (document:length doc)))

(define (%last-line doc) (document:line doc (document:length doc)))

(define (%blank-line? doc line)
  (let ([s (%text-start doc line)]) (fx= s (%line-end doc s))))

(define (%comment-line? doc line) (eqv? (%char doc (%text-start doc line)) #\#))

(define (%indentation buffer line) (indentation:column buffer (%text-start (buffers:document buffer) line)))

(define (%class? lexeme class) (eq? (syntax:lexeme-class lexeme) class))

(define (%opening buffer p)
  (let ([openings (syntax:openings buffer p)])
    (and (pair? openings) (car (last-pair openings)))))

(define (%string-at buffer p)
  (let ([l (syntax:string-or-comment-at buffer p)])
    (and l (%class? l (syntax:class string)) l)))

(define (%plain? buffer p)
  (not (or (syntax:string-or-comment-at buffer p) (%opening buffer p))))

(define (%looking-at? doc p text)
  (let ([n (string-length text)])
    (let loop ([i 0])
      (or (fx= i n) (and (eqv? (%char doc (fx+ p i)) (string-ref text i)) (loop (fx+ i 1)))))))

(define (%word-end doc p word)
  (and (not (and (fx> p 0) (%symbol-char? (%char doc (fx- p 1)))))
       (%looking-at? doc p word)
       (not (%symbol-char? (%char doc (fx+ p (string-length word)))))
       (fx+ p (string-length word))))

(define (%skip-blanks doc p) (if (%blank? (%char doc p)) (%skip-blanks doc (fx+ p 1)) p))

(define %block-starts '("def" "class" "if" "elif" "else" "try" "except" "finally" "for" "while" "with" "match" "case"))

;; An async form gives "async", so no dedenter takes it for its opener.
(define (%block-start doc p)
  (let ([async-end (%word-end doc p "async")])
    (if async-end
        (let* ([q (%skip-blanks doc async-end)]
               [end (and (fx> q async-end) (exists (lambda (word) (%word-end doc q word)) '("def" "for" "with")))])
          (if end (values "async" end) (values #f #f)))
        (let ([word (find (lambda (word) (%word-end doc p word)) %block-starts)])
          (if word (values word (fx+ p (string-length word))) (values #f #f))))))

(define (%block-start? doc p)
  (let-values ([(word end) (%block-start doc p)]) (and word #t)))

(define (%defun-start? doc p)
  (let ([end (or (%word-end doc p "def") (%word-end doc p "class")
                 (let ([end (%word-end doc p "async")])
                   (and end (%word-end doc (%skip-blanks doc end) "def"))))])
    (and end (fx> (%skip-blanks doc end) end) (%symbol-char? (%char doc (%skip-blanks doc end))))))

(define (%block-ender? doc p)
  (or (exists (lambda (word) (%word-end doc p word)) '("break" "continue" "pass" "raise" "return"))
      (and (not (and (fx> p 0) (%symbol-char? (%char doc (fx- p 1)))))
           (exists (lambda (call)
                     (and (%looking-at? doc p call)
                          (eqv? (%char doc (%skip-blanks doc (fx+ p (string-length call)))) #\()))
                   '("os._exit" "os.exit" "sys.exit" "exit" "quit")))))

;; A backslash after the brackets of a statement continues it, so a line
;; whose end is inside brackets is read on to the line that leaves them.
(define (%ends-with-backslash? buffer line)
  (let* ([doc (buffers:document buffer)] [last (%last-line doc)])
    (let loop ([line line])
      (let* ([e (%line-end doc (indentation:text-start doc line))]
             [backslash? (eqv? (%char doc (fx- e 1)) #\\)])
        (if (and (not backslash?) (fx< line last) (%opening buffer e))
            (loop (fx+ line 1))
            backslash?)))))

(define (%statement-start-line buffer line)
  (let ([doc (buffers:document buffer)])
    (let loop ([line line])
      (let ([context (and (fx> line 1)
                          (let ([s (indentation:text-start doc line)]) (or (%opening buffer s) (%string-at buffer s))))])
        (cond
          [context (loop (document:line doc (syntax:lexeme-start context)))]
          [(and (fx> line 1) (%ends-with-backslash? buffer (fx- line 1))) (loop (fx- line 1))]
          [else line])))))

(define (%statement-end-line buffer line)
  (let* ([doc (buffers:document buffer)] [last (%last-line doc)])
    (let loop ([line line])
      (let ([e (%line-end doc (indentation:text-start doc line))])
        (if (and (fx< line last)
                 (or (%opening buffer e) (%string-at buffer e) (eqv? (%char doc (fx- e 1)) #\\)))
            (loop (fx+ line 1))
            line)))))

(define (%code-end-before buffer p)
  (let ([doc (buffers:document buffer)])
    (let loop ([p p])
      (let ([c (and (fx> p 0) (%char doc (fx- p 1)))])
        (cond
          [(not c) p]
          [(or (%blank? c) (char=? c #\newline)) (loop (fx- p 1))]
          [(let ([l (syntax:lexeme-ending-at buffer p)]) (and l (%class? l (syntax:class comment)) l))
           => (lambda (comment) (loop (syntax:lexeme-start comment)))]
          [else p])))))

(define (%code-start-after buffer p)
  (let ([doc (buffers:document buffer)])
    (let loop ([p p])
      (let ([c (%char doc p)])
        (cond
          [(not c) p]
          [(or (%blank? c) (char=? c #\newline)) (loop (fx+ p 1))]
          [(let ([l (syntax:lexeme-starting-at buffer p)]) (and l (%class? l (syntax:class comment)) l))
           => (lambda (comment) (loop (syntax:lexeme-end comment)))]
          [else p])))))

(define (%rest-blank-or-comment? doc p)
  (let ([c (%char doc (%skip-blanks doc p))]) (or (not c) (char=? c #\newline) (char=? c #\#))))

(define %simple-operators (string->list "+-/&^~|*<>=%"))

(define %assignment-operators '("//=" "**=" ">>=" "<<=" "+=" "-=" "*=" "/=" "%=" "&=" "^=" "|=" "="))

(define (%plain-character? c) (and c (not (char=? c #\newline)) (not (memv c %simple-operators))))

(define (%assignment? buffer line)
  (let* ([doc (buffers:document buffer)] [s (%text-start doc line)] [e (%line-end doc s)])
    (let loop ([j s])
      (and (fx< j e)
           (or (and (%plain-character? (%char doc j))
                    (exists (lambda (operator)
                              (let ([k (fx+ j 1 (string-length operator))])
                                (and (%looking-at? doc (fx+ j 1) operator)
                                     (fx< k e)
                                     (%plain-character? (%char doc k))
                                     (%plain? buffer k))))
                            %assignment-operators))
               (loop (fx+ j 1)))))))

(define (%string-statement? doc p)
  (let* ([p (if (memv (%char doc p) '(#\u #\U)) (fx+ p 1) p)]
         [p (if (memv (%char doc p) '(#\r #\R)) (fx+ p 1) p)])
    (and (memv (%char doc p) '(#\" #\')) #t)))

(define (%docstring? buffer literal)
  (let* ([doc (buffers:document buffer)]
         [line (%statement-start-line buffer (document:line doc (syntax:lexeme-start literal)))]
         [start (%text-start doc line)])
    (and (%string-statement? doc start)
         (not (%assignment? buffer line))
         (let loop ([start start] [count 1])
           (let ([q (%code-end-before buffer start)])
             (or (not (%char doc (fx- q 1)))
                 (let* ([before-line (%statement-start-line buffer (document:line doc (fx- q 1)))]
                        [before (%text-start doc before-line)])
                   (if (and (fx= (indentation:column buffer before) (indentation:column buffer start))
                            (%string-statement? doc before))
                       (and (fx< count 2) (loop before (fx+ count 1)))
                       (or (%assignment? buffer before-line) (%defun-start? doc before))))))))))

(define %dedenters
  '(("elif" "elif" "if") ("else" "if" "elif" "except" "for" "while") ("except" "except" "try")
    ("finally" "else" "except" "try") ("case" "case")))

;; A block's first case closes no block.
(define (%dedenter buffer line)
  (let* ([doc (buffers:document buffer)] [start (%text-start doc (%statement-start-line buffer line))]
         [word (and (%plain? buffer start) (find (lambda (word) (%word-end doc start word)) (map car %dedenters)))])
    (and word
         (not (and (string=? word "case")
                   (eqv? (%char doc (fx- (%code-end-before buffer start) 1)) #\:)))
         word)))

;; A line between a header and the dedenter indented no deeper than the
;; header ends that block before the dedenter, so the dedenter cannot close it.
(define (%no-back-indent? buffer header-line column dedenter-line)
  (let ([doc (buffers:document buffer)])
    (let loop ([line (fx+ (%statement-end-line buffer header-line) 1)])
      (or (fx>= line dedenter-line)
          (and (or (fx> (%indentation buffer line) column) (%blank-line? doc line) (%comment-line? doc line))
               (loop (fx+ line 1)))))))

(define (%opening-block-columns buffer line word)
  (let ([doc (buffers:document buffer)] [openers (cdr (assoc word %dedenters))])
    (let loop ([header (fx- line 1)] [seen '()] [found '()])
      (if (fx< header 1)
          found
          (let ([start (%text-start doc header)])
            (let-values ([(keyword end) (%block-start doc start)])
              (if (not (and keyword (%plain? buffer start)))
                  (loop (fx- header 1) seen found)
                  (let* ([column (indentation:column buffer start)]
                         [opens? (and (not (memv column seen))
                                      (or (null? seen) (fx< column (apply fxmin seen)))
                                      (%no-back-indent? buffer header column line))]
                         [seen (if opens? (cons column seen) seen)]
                         [found (if (and opens? (member keyword openers)) (cons column found) found)])
                    (if (fx= column 0) found (loop (fx- header 1) seen found))))))))))

(define (%continuation-column buffer doc line bracket)
  (let loop ([p (%text-start doc (fx- line 1))])
    (let ([context (%opening buffer p)])
      (cond
        [(or (not context) (fx< (syntax:lexeme-start context) bracket)) #f]
        [(fx= (syntax:lexeme-start context) bracket) (indentation:column buffer p)]
        [else (loop (%text-start doc (document:line doc (syntax:lexeme-start context))))]))))

(define (%bracket-column buffer doc line open step)
  (let* ([bracket (syntax:lexeme-start open)] [after (syntax:lexeme-end open)]
         [bracket-line (document:line doc bracket)] [first (%text-start doc line)]
         [newline-start? (fx> (document:line doc (%code-start-after buffer after)) bracket-line)])
    (cond
      [(let ([l (syntax:lexeme-starting-at buffer first)]) (and l (%class? l (syntax:class close))))
       (if (%rest-blank-or-comment? doc after)
           (%indentation buffer bracket-line)
           (indentation:column buffer after))]
      [(%continuation-column buffer doc line bracket) => values]
      [(and newline-start? (%block-start? doc (%text-start doc bracket-line)))
       (fx+ (%indentation buffer bracket-line) (fx* step (buffers:with-buffer buffer (def-block-scale))))]
      [newline-start? (fx+ (%indentation buffer bracket-line) step)]
      [else
       (let ([column (indentation:column buffer (%skip-blanks doc after))]
             [header (%text-start doc (%statement-start-line buffer line))])
         (if (and (buffers:with-buffer buffer (block-paren-deeper?))
                  (%block-start? doc header)
                  (fx= column (fx+ (indentation:column buffer header) step)))
             (fx+ column step)
             column))])))

(define (%backslash-column buffer doc line step)
  (let* ([above (fx- line 1)] [first (%text-start doc line)] [above-start (%text-start doc above)])
    (cond
      [(and (eqv? (%char doc first) #\.)
            (let ([dotted (let up ([l above]) (if (and (fx> l 1) (%opening buffer (indentation:text-start doc l))) (up (fx- l 1)) l))])
              (let ([from (indentation:text-start doc dotted)])
                (let search ([p (fx- (%line-end doc from) 1)])
                  (cond
                    [(fx< p from) #f]
                    [(and (eqv? (%char doc p) #\.) (%plain? buffer p)) (indentation:column buffer p)]
                    [else (search (fx- p 1))])))))
       => values]
      [(let-values ([(keyword end) (%block-start doc above-start)]) (and keyword end))
       => (lambda (end)
            (let ([column (indentation:column buffer (%skip-blanks doc end))])
              (if (fx= column (fx+ (indentation:column buffer above-start) step)) (fx+ column step) column)))]
      [(or (%assignment? buffer above) (fx= above 1) (not (%ends-with-backslash? buffer (fx- above 1))))
       (fx+ (indentation:column buffer above-start) step)]
      [else (indentation:column buffer above-start)])))

(define (%indentation-of buffer line)
  (let* ([doc (buffers:document buffer)] [step (%step buffer)] [s (indentation:text-start doc line)] [first (%text-start doc line)])
    (cond
      [(fx= line 1) 0]
      [(%string-at buffer s)
       => (lambda (literal)
            (let ([base (%indentation buffer (document:line doc (syntax:lexeme-start literal)))])
              (if (%docstring? buffer literal) (fxmax base (indentation:column buffer first)) base)))]
      [(%opening buffer s) => (lambda (open) (%bracket-column buffer doc line open step))]
      [(%ends-with-backslash? buffer (fx- line 1)) (%backslash-column buffer doc line step)]
      [(let ([q (%code-end-before buffer first)])
         (and (eqv? (%char doc (fx- q 1)) #\:)
              (let ([header (%text-start doc (%statement-start-line buffer (document:line doc (fx- q 1))))])
                (and (%block-start? doc header) (fx+ (indentation:column buffer header) step)))))
       => values]
      [(%dedenter buffer line)
       => (lambda (word)
            (let ([columns (%opening-block-columns buffer (%statement-start-line buffer line) word)])
              (if (null? columns) 0 columns)))]
      [else
       (let ([q (let back ([p first])
                  (let ([c (%char doc (fx- p 1))])
                    (if (and c (or (%blank? c) (char=? c #\newline))) (back (fx- p 1)) p)))])
         (if (not (%char doc (fx- q 1)))
             0
             (let* ([statement-line (%statement-start-line buffer (document:line doc (fx- q 1)))]
                    [statement (%text-start doc statement-line)]
                    [column (indentation:column buffer statement)])
               (cond
                 [(%comment-line? doc statement-line) column]
                 [(%block-ender? doc statement) (fxmax 0 (fx- column step))]
                 [else column]))))])))

(define (%check-line who buffer position)
  (unless (buffers:buffer? buffer)
    (assertion-violation who "not a buffer" buffer))
  (unless (and (fixnum? position) (fx<= 0 position (document:length (buffers:document buffer))))
    (assertion-violation who "not a position in the buffer" position)))

(define (indenter buffer position)
  (%check-line 'python:indenter buffer position)
  (let* ([step (%step buffer)]
         [found (%indentation-of buffer (document:line (buffers:document buffer) position))])
    (if (list? found)
        (list-sort fx< found)
        (let loop ([column (fx* step (fxquotient (fx- found 1) step))] [acc (list found)])
          (if (fx< column 0) acc (loop (fx- column step) (if (fx< column found) (cons column acc) acc)))))))

(define (%closing-quotes-start doc literal)
  (let ([start (syntax:lexeme-start literal)])
    (fx- (syntax:lexeme-end literal) (if (or (%looking-at? doc start "\"\"\"") (%looking-at? doc start "'''")) 3 1))))

;; Emacs's python-indent-region: indentation that is not redundant in
;; Python is kept where it may be the user's meaning, and a string's text is
;; left as written.
(define (region-indenter buffer position)
  (%check-line 'python:region-indenter buffer position)
  (let* ([doc (buffers:document buffer)] [line (document:line doc position)] [first (%text-start doc line)]
         [literal (%string-at buffer (indentation:text-start doc line))])
    (and (not (and (fx> line 1)
                   (or (%blank-line? doc (fx- line 1))
                       (and (%comment-line? doc (fx- line 1)) (not (%comment-line? doc line))))))
         (or (not literal)
             (and (not (syntax:lexeme-open-ended? literal)) (fx= first (%closing-quotes-start doc literal)))
             (%docstring? buffer literal))
         (not (or (%block-start? doc first) (%block-ender? doc first)))
         (indenter buffer position))))

(define (guessed-step buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'python:guessed-step "not a buffer" buffer))
  (let* ([doc (buffers:document buffer)] [last (%last-line doc)])
    (let loop ([line 1])
      (and (fx<= line last)
           (let* ([s (indentation:text-start doc line)]
                  [colon (and (%block-start? doc s)
                              (%plain? buffer s)
                              (let ([q (%code-end-before buffer (%line-end doc (indentation:text-start doc (%statement-end-line buffer line))))])
                                (and (eqv? (%char doc (fx- q 1)) #\:) q)))])
             (if colon
                 (let ([body (%code-start-after buffer colon)])
                   (and (%char doc body)
                        (let ([column (indentation:column buffer body)]) (and (fx> column 0) column))))
                 (loop (fx+ line 1))))))))

(tables:set! indentation:indenters mode indenter)
(tables:set! indentation:region-indenters mode region-indenter)
;; Emacs's python-base-mode inhibits reindenting the line RET ends, since
;; Python's indentation is not redundant: a line's column is its meaning.
(hooks:add! mode-hook
  (lambda ()
    (options:set-local! editing:electric-reindent #f)
    (options:set-local! editing:delete-backward-dedents? #t)))
(tables:set! indentation:step-guessers mode guessed-step)
(keys:bind! keymap "S-TAB" editing:dedent-line)
(keys:bind! keymap "C-c <" editing:shift-left)
(keys:bind! keymap "C-c >" editing:shift-right)

(library (editorconfig properties)
  (export file-properties error-text)
  (import (chezscheme))

  (define-record-type char-class (sealed #t) (fields negated? members))
  (define-record-type alternatives (sealed #t) (fields choices))
  (define-record-type number-range (sealed #t) (fields low high))

  (define (escaped? s i) (and (fx> i 0) (char=? (string-ref s (fx- i 1)) #\\)))

  ;; char-numeric? also holds for other scripts' digits, which
  ;; string->number does not read.
  (define (digit? c) (char<=? #\0 c #\9))

  ;; As EditorConfig's reference core does, braces open alternatives only
  ;; when as many open as close, not counting one after a backslash.
  (define (braces-match? s)
    (let loop ([i 0] [open 0] [close 0])
      (if (fx= i (string-length s))
          (fx= open close)
          (let ([c (string-ref s i)])
            (cond
              [(escaped? s i) (loop (fx+ i 1) open close)]
              [(char=? c #\{) (loop (fx+ i 1) (fx+ open 1) close)]
              [(char=? c #\}) (loop (fx+ i 1) open (fx+ close 1))]
              [else (loop (fx+ i 1) open close)])))))

  (define (numeric-range text)
    (define (integer-end i)
      (let ([i (if (and (fx< i (string-length text)) (memv (string-ref text i) '(#\+ #\-))) (fx+ i 1) i)])
        (let loop ([j i])
          (if (and (fx< j (string-length text)) (digit? (string-ref text j)))
              (loop (fx+ j 1))
              (and (fx> j i) j)))))
    (let ([low-end (integer-end 0)])
      (and low-end
           (fx<= (fx+ low-end 2) (string-length text))
           (string=? (substring text low-end (fx+ low-end 2)) "..")
           (let ([high-end (integer-end (fx+ low-end 2))])
             (and (eqv? high-end (string-length text))
                  (make-number-range (string->number (substring text 0 low-end))
                                     (string->number (substring text (fx+ low-end 2) high-end))))))))

  ;; As the reference core reads it, a class with a / before its ] is no
  ;; class, and its [ is a plain character.
  (define (parse-class s i)
    (let* ([n (string-length s)]
           [negated? (and (fx< i n) (memv (string-ref s i) '(#\! #\^)) #t)])
      (let loop ([j (if negated? (fx+ i 1) i)] [members '()])
        (cond
          [(fx= j n) (values #f i)]
          [(char=? (string-ref s j) #\]) (values (make-char-class negated? (reverse members)) (fx+ j 1))]
          [(char=? (string-ref s j) #\/) (values #f i)]
          [(and (char=? (string-ref s j) #\\) (fx< (fx+ j 1) n))
           (loop (fx+ j 2) (cons (string-ref s (fx+ j 1)) members))]
          [(and (char=? (string-ref s j) #\-) (pair? members) (char? (car members))
                (fx< (fx+ j 1) n) (not (char=? (string-ref s (fx+ j 1)) #\])))
           (loop (fx+ j 2) (cons (cons (car members) (string-ref s (fx+ j 1))) (cdr members)))]
          [else (loop (fx+ j 1) (cons (string-ref s j) members))]))))

  (define (brace-scan s i)
    (let loop ([j i] [escape? #f])
      (cond
        [(fx= j (string-length s)) (values j #f)]
        [escape? (loop (fx+ j 1) #f)]
        [(char=? (string-ref s j) #\\) (loop (fx+ j 1) #t)]
        [(char=? (string-ref s j) #\,) (values j #t)]
        [(char=? (string-ref s j) #\}) (values j #f)]
        [else (loop (fx+ j 1) #f)])))

  (define (parse-glob s)
    (define n (string-length s))
    (define braces-pair? (braces-match? s))
    (define (sequence i inside?)
      (let loop ([i i] [elements '()])
        (if (fx= i n)
            (values (reverse elements) i)
            (let ([c (string-ref s i)])
              (cond
                [(char=? c #\\)
                 (if (fx< (fx+ i 1) n)
                     (loop (fx+ i 2) (cons (string-ref s (fx+ i 1)) elements))
                     (loop (fx+ i 1) elements))]
                [(char=? c #\*)
                 (if (and (fx< (fx+ i 1) n) (char=? (string-ref s (fx+ i 1)) #\*))
                     (loop (fx+ i 2) (cons 'star-star elements))
                     (loop (fx+ i 1) (cons 'star elements)))]
                [(char=? c #\?) (loop (fx+ i 1) (cons 'any elements))]
                [(char=? c #\[)
                 (let-values ([(class next) (parse-class s (fx+ i 1))])
                   (if class (loop next (cons class elements)) (loop (fx+ i 1) (cons c elements))))]
                [(char=? c #\{)
                 (let-values ([(j comma?) (brace-scan s (fx+ i 1))])
                   (cond
                     [(and (not comma?) (fx< j n))
                      (let ([text (substring s (fx+ i 1) j)])
                        (loop (fx+ j 1)
                              (cond
                                [(numeric-range text) => (lambda (range) (cons range elements))]
                                [else (append (list #\}) (reverse (parse-glob text)) (list #\{) elements)])))]
                     [braces-pair?
                      (let-values ([(found next) (choices (fx+ i 1))])
                        (if found
                            (loop next (cons (make-alternatives found) elements))
                            (loop (fx+ i 1) (cons c elements))))]
                     [else (loop (fx+ i 1) (cons c elements))]))]
                [(and inside? (memv c '(#\, #\}))) (values (reverse elements) i)]
                [(and (char=? c #\/) (fx<= (fx+ i 4) n) (string=? (substring s (fx+ i 1) (fx+ i 4)) "**/"))
                 (loop (fx+ i 4) (cons 'dirs elements))]
                [else (loop (fx+ i 1) (cons c elements))])))))
    (define (choices i)
      (let loop ([i i] [found '()])
        (let-values ([(elements next) (sequence i #t)])
          (cond
            [(fx= next n) (values #f next)]
            [(char=? (string-ref s next) #\,) (loop (fx+ next 1) (cons elements found))]
            [else (values (reverse (cons elements found)) (fx+ next 1))]))))
    (let-values ([(elements end) (sequence 0 #f)])
      (assert (fx= end n))
      elements))

  (define (class-matches? class c)
    (let ([in? (exists (lambda (m) (if (pair? m) (char<=? (car m) c (cdr m)) (char=? m c))) (char-class-members class))])
      (if (char-class-negated? class) (not in?) in?)))

  ;; The reference cores take no leading zero, so 060 is not 60.
  (define (range-matches? range s i j)
    (let* ([text (substring s i j)] [value (string->number text)])
      (and (integer? value) (exact? value)
           (string=? (number->string value) text)
           (<= (number-range-low range) value (number-range-high range)))))

  (define (matches? elements s i k)
    (define n (string-length s))
    (if (null? elements)
        (k i)
        (let ([e (car elements)] [rest (cdr elements)])
          (define (next j) (matches? rest s j k))
          (cond
            [(char? e) (and (fx< i n) (char=? (string-ref s i) e) (next (fx+ i 1)))]
            [(eq? e 'any) (and (fx< i n) (not (char=? (string-ref s i) #\/)) (next (fx+ i 1)))]
            [(eq? e 'star)
             (let loop ([j i])
               (or (next j) (and (fx< j n) (not (char=? (string-ref s j) #\/)) (loop (fx+ j 1)))))]
            [(eq? e 'star-star)
             (let loop ([j i])
               (or (next j) (and (fx< j n) (loop (fx+ j 1)))))]
            [(eq? e 'dirs)
             (and (fx< i n) (char=? (string-ref s i) #\/)
                  (let loop ([j (fx+ i 1)])
                    (or (and (char=? (string-ref s (fx- j 1)) #\/) (next j))
                        (and (fx< j n) (loop (fx+ j 1))))))]
            [(char-class? e) (and (fx< i n) (class-matches? e (string-ref s i)) (next (fx+ i 1)))]
            [(alternatives? e) (exists (lambda (choice) (matches? choice s i next)) (alternatives-choices e))]
            [(number-range? e)
             (let loop ([j (if (and (fx< i n) (char=? (string-ref s i) #\-)) (fx+ i 1) i)])
               (and (fx< j n) (digit? (string-ref s j))
                    (or (and (range-matches? e s i (fx+ j 1)) (next (fx+ j 1)))
                        (loop (fx+ j 1)))))]))))

  (define (glob-matches? elements name)
    (matches? elements name 0 (lambda (i) (fx= i (string-length name)))))

  ;; The specification anchors a glob at its file's folder only when it
  ;; holds a /, and then a leading / changes nothing.
  (define (section-matches? glob name)
    (if (memv #\/ (string->list glob))
        (glob-matches? (parse-glob (if (char=? (string-ref glob 0) #\/) (substring glob 1 (string-length glob)) glob)) name)
        (or (glob-matches? (parse-glob glob) name)
            (glob-matches? (parse-glob (string-append "**/" glob)) name))))

  (define (trim s)
    (let loop ([start 0] [end (string-length s)])
      (cond
        [(and (fx< start end) (char-whitespace? (string-ref s start))) (loop (fx+ start 1) end)]
        [(and (fx< start end) (char-whitespace? (string-ref s (fx- end 1)))) (loop start (fx- end 1))]
        [else (substring s start end)])))

  (define (split-lines text)
    (let loop ([i 0] [start 0] [found '()])
      (cond
        [(fx= i (string-length text)) (reverse (cons (substring text start i) found))]
        [(char=? (string-ref text i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring text start i) found))]
        [else (loop (fx+ i 1) start found)])))

  ;; Emacs reads a section's name up to the last ] that only a comment
  ;; follows, as older EditorConfig files wrote one there.
  (define (section-name line)
    (and (char=? (string-ref line 0) #\[)
         (let loop ([i (fx- (string-length line) 1)])
           (and (fx> i 0)
                (if (and (char=? (string-ref line i) #\])
                         (let ([after (trim (substring line (fx+ i 1) (string-length line)))])
                           (or (string=? after "") (memv (string-ref after 0) '(#\# #\;)))))
                    (substring line 1 i)
                    (loop (fx- i 1)))))))

  ;; Emacs and the reference cores split a pair at the first = or :.
  (define (pair-of line)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length line)) #f]
        [(memv (string-ref line i) '(#\= #\:))
         (let ([key (trim (substring line 0 i))])
           (and (not (string=? key ""))
                (cons (string-downcase key) (trim (substring line (fx+ i 1) (string-length line))))))]
        [else (loop (fx+ i 1))])))

  (define (parse path text)
    (let loop ([lines (split-lines text)] [number 1] [preamble '()] [sections '()])
      (define (with-pair pair)
        (if (null? sections)
            (values (cons pair preamble) sections)
            (values preamble (cons (cons (caar sections) (cons pair (cdar sections))) (cdr sections)))))
      (if (null? lines)
          (values (reverse preamble)
                  (reverse (map (lambda (section) (cons (car section) (reverse (cdr section)))) sections)))
          (let ([line (trim (car lines))])
            (cond
              [(or (string=? line "") (memv (string-ref line 0) '(#\# #\;)))
               (loop (cdr lines) (fx+ number 1) preamble sections)]
              [(section-name line) => (lambda (name) (loop (cdr lines) (fx+ number 1) preamble (cons (list name) sections)))]
              [(pair-of line)
               => (lambda (pair)
                    (let-values ([(preamble sections) (with-pair pair)])
                      (loop (cdr lines) (fx+ number 1) preamble sections)))]
              [else (errorf 'file-properties "~a:~a: ~s is not a section, a pair or a comment" path number line)])))))

  (define (read-text path)
    (guard (c [(or (i/o-file-does-not-exist-error? c) (i/o-file-protection-error? c)) #f])
      (let* ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)]
             [text (if (eof-object? bytes) "" (utf8->string bytes))])
        (if (and (fx> (string-length text) 0) (char=? (string-ref text 0) #\xFEFF))
            (substring text 1 (string-length text))
            text))))

  (define (folder-above folder)
    (let loop ([i (fx- (string-length folder) 1)])
      (cond
        [(fx<= i 0) "/"]
        [(char=? (string-ref folder (fx- i 1)) #\/) (substring folder 0 i)]
        [else (loop (fx- i 1))])))

  ;; The root's file comes first, so a nearer file's pairs are set last
  ;; and win.
  (define (files-above path)
    (let loop ([folder (folder-above path)] [found '()])
      (let* ([config (string-append folder ".editorconfig")] [text (read-text config)])
        (let-values ([(preamble sections) (if text (parse config text) (values '() '()))])
          (let ([found (if text (cons (cons (substring path (string-length folder) (string-length path)) sections) found) found)]
                [root? (let ([root (assoc "root" preamble)]) (and root (string-ci=? (cdr root) "true")))])
            (if (or root? (string=? folder "/"))
                found
                (loop (folder-above folder) found)))))))

  (define known-keys '("end_of_line" "indent_style" "indent_size" "insert_final_newline" "trim_trailing_whitespace" "charset"))

  (define (file-properties path)
    (unless (and (string? path) (fx> (string-length path) 0) (char=? (string-ref path 0) #\/))
      (assertion-violation 'file-properties "not an absolute path" path))
    (let ([merged (make-hashtable string-hash string=?)])
      (for-each
        (lambda (file)
          (for-each
            (lambda (section)
              (when (section-matches? (car section) (car file))
                (for-each (lambda (pair) (hashtable-set! merged (car pair) (cdr pair))) (cdr section))))
            (cdr file)))
        (files-above path))
      (let-values ([(keys settings) (hashtable-entries merged)])
        (list-sort (lambda (a b) (string<? (car a) (car b)))
          (fold-left
            (lambda (kept key value)
              (let ([value (if (member key known-keys) (string-downcase value) value)])
                (if (string=? value "unset") kept (cons (cons key value) kept))))
            '() (vector->list keys) (vector->list settings))))))

  (define (error-text c)
    (let ([message (if (message-condition? c) (condition-message c) "failed")]
          [irritants (if (irritants-condition? c) (condition-irritants c) '())])
      (if (format-condition? c)
          (apply format message irritants)
          (format "~a~{ ~s~}" message irritants)))))

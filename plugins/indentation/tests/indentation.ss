(import (tuna) (test) (hooks) (options) (tables) (modes) (prog) (buffers) (document) (views) (indentation) (indentation-test nesting))

(define (raised? who message)
  (lambda (c)
    (and (who-condition? c) (eq? who (condition-who c))
         (message-condition? c) (string=? message (condition-message c)))))

(define (text b) (document:text (buffers:document b)))

(define (nested text)
  (let ([b (buffers:make (buffers:free-name "nested") text)])
    (modes:set-major-mode indentation-test/nesting:mode b)
    b))

(tables:define-table derived-keymap)
(hooks:define-hook derived-hook)
(modes:define-major-mode derived (parent indentation-test/nesting:mode) (keymap derived-keymap) (hook derived-hook))

(test "a blank is a space or a tab, and blanks-end gives the position after the blanks from a start, at most an end"
  (check-equal? '(#t #t #f #f) (map indentation:blank? (list #\space #\tab #\newline 'x)))
  (let ([doc (buffers:document (buffers:make "blanks" " \t x\n"))])
    (check-equal? 4 (indentation:blanks-end doc 1 6))
    (check-equal? 2 (indentation:blanks-end doc 1 2))
    (check-raises (raised? 'indentation:blanks-end "not a range in the document") (indentation:blanks-end doc 3 99))))

(test "blanks-start gives the position before the blanks that end at an end, at least a start"
  (let ([doc (buffers:document (buffers:make "trailing" "x \t \ny"))])
    (check-equal? 2 (indentation:blanks-start doc 1 5))
    (check-equal? 4 (indentation:blanks-start doc 4 5))
    (check-raises (raised? 'indentation:blanks-start "not a range in the document") (indentation:blanks-start doc 5 3))))

(test "indenter looks a mode's indenter up along its ancestry, or gives #f; it takes a mode"
  (check (eq? indentation-test/nesting:indenter (indentation:indenter indentation-test/nesting:mode)))
  (check (eq? indentation-test/nesting:indenter (indentation:indenter derived)))
  (check-equal? #f (indentation:indenter prog:mode))
  (check-equal? #f (indentation:indenter 'nonesuch))
  (check-raises (raised? 'indentation:indenter "not a mode") (indentation:indenter "nesting")))

(test "line! replaces a line's indentation with spaces to the indenter's column"
  (let ([b (nested "(a\n\t  b")])
    (indentation:line! b 6)
    (check-equal? "(a\n  b" (text b))))

(test "a line whose text already starts at its column is not edited, so it keeps its tabs and the buffer stays unmodified"
  (let ([b (buffers:make "tabbed" "(a\n\tb")])
    (modes:set-major-mode indentation-test/nesting:mode b)
    (tables:set! indentation:indenters indentation-test/nesting:mode (lambda (buffer position) 8))
    (let ([version (buffers:version b)])
      (indentation:line! b 5)
      (check-equal? (list version #f "(a\n\tb") (list (buffers:version b) (buffers:modified? b) (text b))))
    (tables:set! indentation:indenters indentation-test/nesting:mode indentation-test/nesting:indenter)))

(test "an indenter that returns #f leaves the line as it is"
  (let ([b (nested "(a\n     b")])
    (tables:set! indentation:indenters indentation-test/nesting:mode (lambda (buffer position) #f))
    (indentation:line! b 6)
    (check-equal? "(a\n     b" (text b))
    (tables:set! indentation:indenters indentation-test/nesting:mode indentation-test/nesting:indenter)))

(test "a cursor of any view showing the buffer in the indentation, or at its end, ends after it; other cursors keep their place in the text"
  (let* ([b (nested "(a\nb c")] [v (views:make b)] [w (views:make b)])
    (views:set-point! v 4)
    (views:set-point! w 6)
    (indentation:line! b 5)
    (check-equal? '("(a\n  b c" 6 8) (list (text b) (views:point v) (views:point w)))
    (views:drop! v)
    (views:drop! w)))

(test "an indenter that raises, or returns neither a column, an ascending list of columns nor #f, raises an indenter-error naming it; a bad argument raises another condition"
  (let ([b (nested "x")])
    (tables:set! indentation:indenters indentation-test/nesting:mode (lambda (buffer position) "two"))
    (check-raises (raised? 'indentation:line! "the indenter returned neither a column, an ascending list of columns nor #f")
      (indentation:line! b 1))
    (for-each
      (lambda (wrong)
        (tables:set! indentation:indenters indentation-test/nesting:mode (lambda (buffer position) wrong))
        (check-raises indentation:indenter-error? (indentation:line! b 1)))
      (list '() '(4 2) '(2 2) '(0 x) '(-1 3)))
    (tables:set! indentation:indenters indentation-test/nesting:mode (lambda (buffer position) "two"))
    (check-raises indentation:indenter-error? (indentation:line! b 1))
    (tables:set! indentation:indenters indentation-test/nesting:mode (lambda (buffer position) (error 'nesting-indenter "no rule")))
    (check-raises (raised? 'indentation:line! "the indenter of indentation-test/nesting:mode raised: Exception in nesting-indenter: no rule")
      (indentation:line! b 1))
    (check-raises indentation:indenter-error? (indentation:line! b 1))
    (tables:set! indentation:indenters indentation-test/nesting:mode (lambda (buffer position) (raise 'no-rule)))
    (check-raises (raised? 'indentation:line! "the indenter of indentation-test/nesting:mode raised: no-rule") (indentation:line! b 1))
    (check-raises (lambda (c) (and (indentation:indenter-error? c) (assertion-violation? c))) (indentation:line! b 1))
    (tables:set! indentation:indenters indentation-test/nesting:mode indentation-test/nesting:indenter)
    (check-raises (raised? 'indentation:line! "not a position in the buffer") (indentation:line! b 9))
    (check-raises (lambda (c) (not (indentation:indenter-error? c))) (indentation:line! b 9))
    (check-raises (raised? 'indentation:lines! "not a buffer") (indentation:lines! 'b))))

(test "lines! indents the lines of a range, or of the whole buffer; empty lines stay empty"
  (let ([b (nested "(a\n(b\n\nc\nd))")])
    (indentation:lines! b 4 6)
    (check-equal? "(a\n  (b\n\nc\nd))" (text b))
    (indentation:lines! b)
    (check-equal? "(a\n  (b\n\n    c\n    d))" (text b))))

(test "lines! keeps each cursor's place: one in the indentation stays, or ends where indentation that shrank past it ends"
  (let* ([b (nested "(a\n      b\nc")] [v (views:make b)] [w (views:make b)])
    (views:set-point! v 4)
    (views:set-point! w 8)
    (indentation:lines! b)
    (check-equal? '("(a\n  b\n  c" 4 6) (list (text b) (views:point v) (views:point w)))
    (views:drop! v)
    (views:drop! w)))

(test "with no indenter, a line gets the indentation of the nearest line above that holds more than blanks, the first line none"
  (let ([b (buffers:make "plain" "  a\n\n    \nb")])
    (indentation:line! b 11)
    (check-equal? "  a\n\n    \n  b" (text b))
    (let ([first (buffers:make "first" "   a")])
      (indentation:line! first 1)
      (check-equal? "a" (text first)))))

(define (fixed column)
  (let ([b (buffers:make (buffers:free-name "fixed") "(a\n   b")])
    (modes:set-major-mode derived b)
    (tables:set! indentation:indenters derived (lambda (buffer position) column))
    b))

(test "with use-tabs? on in a buffer, its indentation is tabs as far as they reach at its tab width, then spaces; off, spaces"
  (let ([b (fixed 9)])
    (buffers:with-buffer b
      (options:set-local! views:tab-width 4)
      (options:set-local! indentation:use-tabs? #t))
    (indentation:line! b 5)
    (check-equal? "(a\n\t\t b" (text b))
    (buffers:with-buffer b (options:set-local! indentation:use-tabs? #f))
    (tables:set! indentation:indenters derived (lambda (buffer position) 10))
    (indentation:line! b 5)
    (check-equal? "(a\n          b" (text b)))
  (tables:remove! indentation:indenters derived))

(test "a buffer's columns count a tab to the next multiple of its tab width"
  (let ([b (buffers:make (buffers:free-name "tabs") "\tx\n\t\ty")])
    (check-equal? '(9 16) (list (indentation:column b 3) (indentation:column b 6)))
    (buffers:with-buffer b (options:set-local! views:tab-width 4))
    (check-equal? '(5 8) (list (indentation:column b 3) (indentation:column b 6)))
    (check-equal? '(5 6) (list (indentation:column-position b 2 6) (indentation:column-position b 2 8)))
    (check-raises (raised? 'indentation:column "not a buffer") (indentation:column "tabs" 1))))

(test "blanks gives the text from one column to another, tabs first where use-tabs? is true, as Emacs's indent-to"
  (let ([b (buffers:make (buffers:free-name "blanks") "")])
    (check-equal? '("      " "") (list (indentation:blanks b 2 8) (indentation:blanks b 5 3)))
    (buffers:with-buffer b (options:set-local! indentation:use-tabs? #t))
    (check-equal? '("\t\t " "  " "\t") (list (indentation:blanks b 0 17) (indentation:blanks b 1 3) (indentation:blanks b 2 8)))))

(test "relative-column gives the next indent point after a position's column on the nearest line above that is not empty, or #f"
  (let ([b (buffers:make (buffers:free-name "relative") "  ab cd\n\n  xxxxx\n")])
    (check-equal? '(2 5 5 #f) (map (lambda (p) (indentation:relative-column b p)) '(10 12 13 16)))
    (check-equal? #f (indentation:relative-column b 1))))

(test "step is 4 by default and only a positive fixnum; a buffer reads its own local value"
  (check-equal? 4 (indentation:step))
  (check-raises serious-condition? (options:set! indentation:step 0))
  (check-raises serious-condition? (options:set! indentation:step 2.5))
  (let ([b (buffers:make (buffers:free-name "stepped") "")])
    (buffers:with-buffer b (options:set-local! indentation:step 2))
    (check-equal? '(2 4) (list (buffers:with-buffer b (indentation:step)) (indentation:step)))))

(test "guess-step? is true by default and a boolean"
  (check-equal? #t (indentation:guess-step?))
  (check-raises serious-condition? (options:set! indentation:guess-step? 'yes)))

(test "line-to! writes a line's indentation to a column, tabs as use-tabs? says; cursors in the indentation end after it"
  (let* ([b (nested "(a\n      b c")] [v (views:make b)] [w (views:make b)])
    (views:set-point! v 6)
    (views:set-point! w 12)
    (indentation:line-to! b 12 3)
    (check-equal? '("(a\n   b c" 7 9) (list (text b) (views:point v) (views:point w)))
    (buffers:with-buffer b
      (options:set-local! views:tab-width 4)
      (options:set-local! indentation:use-tabs? #t))
    (indentation:line-to! b 4 5)
    (check-equal? "(a\n\t b c" (text b))
    (check-raises (raised? 'indentation:line-to! "not a column") (indentation:line-to! b 4 -1))
    (check-raises (raised? 'indentation:line-to! "not a position in the buffer") (indentation:line-to! b 99 1))
    (views:drop! v)
    (views:drop! w)))

;; A winder's after also runs at each pause of the test's task; these
;; tests press no key, so their task does not pause inside one.
(define (with-entry table key value thunk)
  (let ([before (tables:ref table key #f)])
    (dynamic-wind
      (lambda () (tables:set! table key value))
      thunk
      (lambda () (if before (tables:set! table key before) (tables:remove! table key))))))

(define (with-setting option value thunk)
  (dynamic-wind (lambda () (options:set! option value)) thunk (lambda () (options:unset! option))))

(test "lines! asks a mode's region indenter in place of its indenter, along the mode's ancestry; line! asks the indenter"
  (with-entry indentation:region-indenters indentation-test/nesting:mode
    (lambda (buffer position) (and (eqv? (document:token (buffers:document buffer) (fx+ position 1)) #\b) 5))
    (lambda ()
      (let ([b (nested "(a\n b\n c")])
        (indentation:lines! b)
        (check-equal? "(a\n     b\n c" (text b))
        (let ([d (buffers:make (buffers:free-name "derived") "(a\n b\n c")])
          (modes:set-major-mode derived d)
          (indentation:lines! d)
          (check-equal? "(a\n     b\n c" (text d)))
        (indentation:line! b 12)
        (check-equal? "(a\n     b\n  c" (text b))))))

(test "a mode's own indenter beats a region indenter of a mode it derives from"
  (with-entry indentation:region-indenters indentation-test/nesting:mode (lambda (buffer position) 7)
    (lambda ()
      (with-entry indentation:indenters derived (lambda (buffer position) 3)
        (lambda ()
          (let ([d (buffers:make (buffers:free-name "derived") "(a\n b")])
            (modes:set-major-mode derived d)
            (indentation:lines! d)
            (check-equal? "   (a\n   b" (text d))))))))

(define (with-levels levels text proc)
  (with-entry indentation:indenters derived (lambda (buffer position) levels)
    (lambda ()
      (let ([b (buffers:make (buffers:free-name "levelled") text)])
        (modes:set-major-mode derived b)
        (proc b)))))

(test "an indenter may return its levels, shallowest first: line! and lines! write the deepest, and levels returns them all"
  (with-levels '(0 2 5) "(a\nb\nc"
    (lambda (b)
      (check-equal? '(0 2 5) (indentation:levels b 4))
      (indentation:line! b 4)
      (check-equal? "(a\n     b\nc" (text b))
      (indentation:lines! b)
      (check-equal? "     (a\n     b\n     c" (text b)))))

(test "levels gives a one-column indenter's column as a list, an indenter's #f as no levels, and with no indenter the fallback column"
  (check-equal? '(2) (indentation:levels (nested "(a\nb") 4))
  (with-levels #f "(a\nb" (lambda (b) (check-equal? '() (indentation:levels b 4))))
  (check-equal? '(2) (indentation:levels (buffers:make (buffers:free-name "plain") "  a\nb") 5))
  (check-raises (raised? 'indentation:levels "not a buffer") (indentation:levels 'b 1)))

(test "previous-level gives the deepest level left of the line's text, else the deepest; #f with no levels"
  (with-levels '(0 2 5) "(a\n   b\n  c\nd"
    (lambda (b) (check-equal? '(2 0 5) (map (lambda (p) (indentation:previous-level b p)) '(4 9 13)))))
  (with-levels #f "(a\nb" (lambda (b) (check-equal? #f (indentation:previous-level b 4))))
  (check-raises (raised? 'indentation:previous-level "not a buffer") (indentation:previous-level 'b 1)))

(test "text-start gives the position after the openings of nodes that begin on a line, which an indenter is given"
  (let ([doc (buffers:document (buffers:make (buffers:free-name "starts") "ab\n  c"))])
    (check-equal? '(1 4) (list (indentation:text-start doc 1) (indentation:text-start doc 2)))
    (check-raises (raised? 'indentation:text-start "not a line of the document") (indentation:text-start doc 3))))

(define (mode-step)
  (let ([b (buffers:make (buffers:free-name "guessed") "x")])
    (modes:set-major-mode derived b)
    (buffers:with-buffer b (indentation:step))))

(test "a mode's entry in step-guessers sets the step locally when a buffer takes the mode, while guess-step? is true; it beats the setting"
  (with-setting indentation:step 2
    (lambda ()
      (with-entry indentation:step-guessers derived (lambda (buffer) 3)
        (lambda ()
          (check-equal? 3 (mode-step))
          (with-setting indentation:guess-step? #f
            (lambda ()
              (let ([b (buffers:make (buffers:free-name "unguessed") "x")])
                (modes:set-major-mode derived b)
                (check-equal? 2 (buffers:with-buffer b (indentation:step)))
                (indentation:guess-step b)
                (check-equal? 3 (buffers:with-buffer b (indentation:step))))))))
      (with-entry indentation:step-guessers derived (lambda (buffer) #f)
        (lambda () (check-equal? 2 (mode-step)))))))

(test "a guesser that returns neither a step nor #f raises"
  (with-entry indentation:step-guessers derived (lambda (buffer) 'many)
    (lambda ()
      (with-setting indentation:guess-step? #f
        (lambda ()
          (let ([b (buffers:make (buffers:free-name "wrong") "x")])
            (modes:set-major-mode derived b)
            (check-raises (raised? 'indentation:guess-step "the guesser returned neither a step nor #f")
              (indentation:guess-step b))))))))

(test "an indenter's failure is reported under the procedure called"
  (with-levels "many" "(a\nb"
    (lambda (b)
      (for-each
        (lambda (who call)
          (check-raises (lambda (c) (and (indentation:indenter-error? c) (eq? who (condition-who c)))) (call)))
        '(indentation:line! indentation:lines! indentation:levels indentation:previous-level)
        (list (lambda () (indentation:line! b 4)) (lambda () (indentation:lines! b)) (lambda () (indentation:levels b 4))
              (lambda () (indentation:previous-level b 4)))))))

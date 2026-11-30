(import (tuna) (test) (test-user) (options) (hooks) (commands) (keys) (modes) (tables) (buffers) (views) (indentation) (editing) (syntax)
        (chez-scheme) (editing-test scene) (sexp-test scene) (indentation-test nesting))

(define after sexp-test/scene:after)

(test "C-M-\\ indents the region's lines, less a last line the region ends at the start of"
  (check-equal? "(define (f)\n  x\n  y)" (begin (after "(define (f)\n|x\n    y@)" "C-M-\\") (editing-test/scene:text)))
  (check-equal? "(define (f)\n  x\n    y)" (begin (after "(define (f)\n|x\n@    y)" "C-M-\\") (editing-test/scene:text))))

(test "C-M-q indents the lines of the sexp after the cursor"
  (check-equal? "(define (f)\n  (g\n   x))" (begin (after "|(define (f)\n (g\n x))" "C-M-q") (editing-test/scene:text))))

(test "indent-defun indents the lines of the top-level form around the cursor"
  (sexp-test/scene:show! "(define (f)\n x|\n y)")
  (editing-test/scene:run editing:indent-defun)
  (check-equal? "(define (f)\n  x\n  y)" (editing-test/scene:text)))

(test "C-x TAB then <right> moves the region's lines a column at a time, until another key"
  (sexp-test/scene:show! "(f\n |a\n b@)")
  (test-user:press! "C-x TAB <right> <right>")
  (check-equal? "(f\n   a\n   b)" (editing-test/scene:text))
  (test-user:press! "C-g <right>")
  (check-equal? "(f\n   a\n   b)" (editing-test/scene:text)))

(test "C-x TAB with a count moves the lines that many columns"
  (check-equal? "(f\n    a\n    b)" (begin (after "(f\n |a\n b@)" "M-3 C-x TAB") (editing-test/scene:text))))

(test "C-j with electric indentation on breaks the line without indenting, as Emacs's electric-newline-and-maybe-indent"
  (check-equal? "(a \n|b)" (after "(a |b)" "C-j")))

(test "newline-and-indent deletes the blanks before the cursor, breaks the line and indents"
  (sexp-test/scene:show! "(a    |b)")
  (editing-test/scene:run editing:newline-and-indent)
  (check-equal? "(a\n |b)" (sexp-test/scene:shown)))

(define tab-calls '())

(define (noting name result) (lambda () (set! tab-calls (cons name tab-calls)) result))

(define declining (noting 'declining #f))

(define acting (noting 'acting #t))

(define unreached (noting 'unreached #t))

;; The entries go before any other plugin's, so the calls noted are the
;; whole run of the hook up to the entry that acts.
(define (tab-calls-after show! marked keys)
  (set! tab-calls '())
  (hooks:add! editing:tab-functions declining -3)
  (hooks:add! editing:tab-functions acting -2)
  (hooks:add! editing:tab-functions unreached -1)
  (show! marked)
  (test-user:press! keys)
  (for-each (lambda (entry) (hooks:remove! editing:tab-functions entry)) (list declining acting unreached))
  (reverse tab-calls))

(define (scheme-tab-calls marked keys) (tab-calls-after sexp-test/scene:show! marked keys))

(define (nesting-tab-calls marked keys)
  (tab-calls-after (lambda (marked) (sexp-test/scene:show-in! indentation-test/nesting:mode marked)) marked keys))

(define (with-tab-settings always first thunk)
  (editing-test/scene:with-setting editing:tab-always-indent always
    (lambda () (editing-test/scene:with-setting editing:tab-first-completion first thunk))))

(test "TAB on a line already indented runs no entry of editing:tab-functions while tab-always-indent is #t, its default"
  (check-equal? #t (editing:tab-always-indent))
  (check-equal? '() (scheme-tab-calls "(a\n |b)" "TAB")))

(test "with tab-always-indent complete, TAB that changes nothing calls the entries in order until one returns true"
  (with-tab-settings 'complete #f
    (lambda ()
      (check-equal? '(declining acting) (scheme-tab-calls "(a\n |b)" "TAB"))
      (check-equal? "(a\n |b)" (sexp-test/scene:shown)))))

(test "with tab-always-indent complete, TAB that indents the line, or acts on a region, runs no entry"
  (with-tab-settings 'complete #f
    (lambda ()
      (check-equal? '() (scheme-tab-calls "(a\n|b)" "TAB"))
      (check-equal? '() (scheme-tab-calls "(a\n |b@)" "TAB")))))

(test "tab-first-completion eol runs the entries on a first TAB only at a line's end, and on a TAB right after TAB anywhere"
  (with-tab-settings 'complete 'eol
    (lambda ()
      (check-equal? '() (scheme-tab-calls "(a\n |b)" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(a\n b|\n c)" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(a\n |b)" "TAB TAB")))))

(test "tab-first-completion word runs them unless a word character follows the cursor"
  (with-tab-settings 'complete 'word
    (lambda ()
      (check-equal? '() (scheme-tab-calls "(a\n |b)" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(a\n b| c)" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(a\n b|)" "TAB")))))

(test "tab-first-completion word-or-paren also leaves out a bracket after the cursor"
  (with-tab-settings 'complete 'word-or-paren
    (lambda ()
      (check-equal? '() (scheme-tab-calls "(a\n b|)" "TAB"))
      (check-equal? '() (scheme-tab-calls "(a\n |(b))" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(a\n b| c)" "TAB")))))

(test "tab-first-completion word-or-paren-or-punct also leaves out punctuation, but not a symbol character, a string's quote or a comment's start"
  (with-tab-settings 'complete 'word-or-paren-or-punct
    (lambda ()
      (check-equal? '() (nesting-tab-calls "a|.b" "TAB"))
      (check-equal? '(declining acting) (nesting-tab-calls "a|-b" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(f \"ab|\")" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(f |\"ab\")" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(f)|; c" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(f |-b)" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(f |'b)" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(f |\\x41;)" "TAB"))
      (check-equal? '(declining acting) (scheme-tab-calls "(a\n |b)" "TAB TAB")))))

(test "tab-first-completion reads the buffer's symbol characters, which advice on syntax:buffer-symbol-characters changes"
  (let ([with-dot (lambda (next buffer) (string-append (next buffer) "."))])
    (with-tab-settings 'complete 'word-or-paren-or-punct
      (lambda ()
        (advice-add! syntax:buffer-symbol-characters with-dot)
        (check-equal? '(declining acting) (nesting-tab-calls "a|.b" "TAB"))
        (advice-remove! syntax:buffer-symbol-characters with-dot)))))

(test "a buffer's local tab-always-indent and its local entries of tab-functions apply to TAB in that buffer alone"
  (set! tab-calls '())
  (let ([b (sexp-test/scene:show! "(a\n |b)")])
    (buffers:with-buffer b
      (options:set-local! editing:tab-always-indent 'complete)
      (hooks:add-local! editing:tab-functions acting))
    (test-user:press! "TAB")
    (check-equal? '(acting) (reverse tab-calls))
    (buffers:with-buffer b
      (hooks:remove-local! editing:tab-functions acting)
      (options:unset-local! editing:tab-always-indent)))
  (check-equal? #t (editing:tab-always-indent))
  (check-equal? '() (scheme-tab-calls "(a\n |b)" "TAB")))

(test "with tab-always-indent #f, TAB after the line's indentation inserts as insert-tab does, with the prefix number; in the indentation it indents"
  (with-tab-settings #f #f
    (lambda ()
      (check-equal? "(a\n b      |)" (sexp-test/scene:after "(a\n b|)" "TAB"))
      (check-equal? "(a\n b              |)" (sexp-test/scene:after "(a\n b|)" "M-2 TAB"))
      (check-equal? "(a\n |b)" (sexp-test/scene:after "(a\n|b)" "TAB"))
      (check-equal? "(a\n        |b)" (sexp-test/scene:after "(a\n|b)" "TAB TAB"))
      (check-equal? '() (scheme-tab-calls "(a\n b|)" "TAB")))))

(define (negative-tab-reports marked keys)
  (let* ([b (sexp-test/scene:show! marked)] [version (buffers:version b)]
         [reports (editing-test/scene:press-reports! keys)])
    (list (sexp-test/scene:shown) reports (= version (buffers:version b)))))

(test "a prefix of 0 or less makes TAB and insert-tab change nothing, the buffer's version included, as Emacs's insert-tab"
  (with-tab-settings #f #f
    (lambda ()
      (editing-test/scene:with-setting indentation:use-tabs? #t
        (lambda ()
          (check-equal? '("(a\n b|)" () #t) (negative-tab-reports "(a\n b|)" "M-- TAB"))
          (check-equal? '("(a\n b|)" () #t) (negative-tab-reports "(a\n b|)" "M-0 TAB"))))
      (check-equal? '("(a\n b|)" () #t) (negative-tab-reports "(a\n b|)" "M-- TAB"))
      (check-equal? '("(a\n b|)" () #t) (negative-tab-reports "(a\n b|)" "M-0 TAB"))))
  (let* ([b (sexp-test/scene:show! "ab|")] [version (buffers:version b)])
    (check-equal? '() (editing-test/scene:reports-during (lambda () (editing-test/scene:run editing:insert-tab -2))))
    (check-equal? "ab|" (sexp-test/scene:shown))
    (check-equal? version (buffers:version b))))

(test "tab-always-indent and tab-first-completion refuse other values"
  (check-raises assertion-violation? (options:set! editing:tab-always-indent 'indent))
  (check-raises assertion-violation? (options:set! editing:tab-first-completion 'punct))
  (check-equal? '(#t #f) (list (editing:tab-always-indent) (editing:tab-first-completion))))

(test "C-u TAB moves the other lines of the sexp after the line's text by the line's change"
  (check-equal? "(define (f)\n  |(g a\n       b))" (after "(define (f)\n|     (g a\n          b))" "C-u TAB")))

(test "insert-tab inserts a tab at each cursor where use-tabs? is true, else blanks to the next tab stop; a count inserts that many"
  (sexp-test/scene:show! "ab|")
  (editing-test/scene:run editing:insert-tab)
  (check-equal? "ab      |" (sexp-test/scene:shown))
  (sexp-test/scene:show! "ab|")
  (editing-test/scene:run editing:insert-tab 2)
  (check-equal? "ab              |" (sexp-test/scene:shown))
  (editing-test/scene:with-setting indentation:use-tabs? #t
    (lambda ()
      (sexp-test/scene:show! "ab|")
      (editing-test/scene:run editing:insert-tab)
      (check-equal? "ab\t|" (sexp-test/scene:shown)))))

(commands:define-command (shift-two)
  "Moves each cursor's lines two columns right."
  (editing:shift-lines! (views:command-view 'shift-two) 2))

(test "shift-lines! moves each cursor's lines, its region's or else its own line, and keeps the regions"
  (sexp-test/scene:show! "(f\n |a\n b@)\n(g\n c)")
  (views:add-cursor! (editing-test/scene:view) 15)
  (editing-test/scene:run shift-two)
  (check-equal? "(f\n   a\n   b)\n(g\n   c)" (editing-test/scene:text))
  (check-equal? '((7 13) (21 #f)) (editing-test/scene:cursors))
  (check-raises (editing-test/scene:raised? 'editing:shift-lines! "not an exact integer")
    (editing:shift-lines! (editing-test/scene:view) 1.5)))

(tables:define-table levelled-keymap)
(hooks:define-hook levelled-hook)
(modes:define-major-mode levelled (keymap levelled-keymap) (hook levelled-hook))

(tables:set! indentation:indenters levelled (lambda (buffer position) (list 0 2 4)))

(define (show-levelled! marked) (sexp-test/scene:show-in! levelled marked))

(define (levelled-after marked command)
  (show-levelled! marked)
  (editing-test/scene:run command)
  (sexp-test/scene:shown))

(test "dedent-line moves the line of each cursor at the end of its line's indentation, past column 0, to the next shallower level, or from the shallowest to the deepest; others stay"
  (check-equal? "a\n  |b" (levelled-after "a\n    |b" editing:dedent-line))
  (check-equal? "a\n|b" (levelled-after "a\n|b" editing:dedent-line))
  (check-equal? "a\n|b\n  c|d" (levelled-after "a\n  |b\n  c|d" editing:dedent-line))
  (check-equal? "(a\n |b)" (begin (after "(a\n |b)" "C-g") (editing-test/scene:run editing:dedent-line) (sexp-test/scene:shown))))

(test "TAB again moves the line to the next shallower level, and from the shallowest back to the deepest"
  (check-equal? '("a\n    |b" "a\n  |b" "a\n|b" "a\n    |b")
                (map (lambda (keys) (show-levelled! "a\n|b") (test-user:press! keys) (sexp-test/scene:shown))
                     '("TAB" "TAB TAB" "TAB TAB TAB" "TAB TAB TAB TAB"))))

(test "with tab-always-indent complete, the TAB after a TAB whose entry of tab-functions acted is no repeat: it indents and completes again, as in Emacs"
  (with-tab-settings 'complete #f
    (lambda ()
      (check-equal? '(declining acting declining acting) (tab-calls-after show-levelled! "a\n    |b" "TAB TAB"))
      (check-equal? "a\n    |b" (sexp-test/scene:shown)))))

(test "with tab-always-indent complete, the TAB after a TAB whose entries all declined is a repeat: it moves the line a level"
  (with-tab-settings 'complete #f
    (lambda ()
      (set! tab-calls '())
      (hooks:add! editing:tab-functions declining -3)
      (show-levelled! "a\n    |b")
      (test-user:press! "TAB TAB")
      (hooks:remove! editing:tab-functions declining)
      (check-equal? '(declining) tab-calls)
      (check-equal? "a\n  |b" (sexp-test/scene:shown)))))

(test "TAB again moves a line with several cursors on it one level"
  (show-levelled! "a\n|b|c")
  (test-user:press! "TAB TAB")
  (check-equal? "a\n  |b|c" (sexp-test/scene:shown)))

(test "C-u TAB right after TAB chooses the previous level too"
  (show-levelled! "a\n|b")
  (test-user:press! "TAB C-u TAB")
  (check-equal? "a\n  |b" (sexp-test/scene:shown)))

(test "with delete-backward-dedents? on, DEL at the end of a line's indentation dedents and elsewhere deletes, at each cursor on its own; off, it deletes"
  (let ([b (show-levelled! "a\n    |b\n  c|")])
    (buffers:with-buffer b (options:set-local! editing:delete-backward-dedents? #t))
    (test-user:press! "DEL")
    (check-equal? "a\n  |b\n  |" (sexp-test/scene:shown)))
  (check-equal? #f (editing:delete-backward-dedents?))
  (show-levelled! "a\n    |b")
  (test-user:press! "DEL")
  (check-equal? "a\n   |b" (sexp-test/scene:shown)))

(test "with delete-backward-dedents? on, DEL deletes a region it would delete rather than dedent"
  (let ([b (show-levelled! "a\n    |b@c")])
    (buffers:with-buffer b (options:set-local! editing:delete-backward-dedents? #t))
    (test-user:press! "DEL")
    (check-equal? "a\n    |c" (sexp-test/scene:shown))))

(test "shift-right and shift-left move each cursor's lines, its region's or its own, by the buffer's step or a count, and keep the regions"
  (let ([b (show-levelled! "a\n|b\nc@")])
    (buffers:with-buffer b (options:set-local! indentation:step 3))
    (editing-test/scene:run editing:shift-right)
    (check-equal? "a\n   b\n   c" (editing-test/scene:text))
    (check (sexp-test/scene:mark))
    (editing-test/scene:run editing:shift-left)
    (check-equal? "a\nb\nc" (editing-test/scene:text)))
  (show-levelled! "a|")
  (editing-test/scene:run editing:shift-right 2)
  (check-equal? "  a" (editing-test/scene:text))
  (editing-test/scene:run editing:shift-left 0)
  (check-equal? "  a" (editing-test/scene:text)))

(test "shift-right, and so indent-rigidly, move a line once however many cursors or regions hold it"
  (let ([b (show-levelled! "|a|b\nc")])
    (buffers:with-buffer b (options:set-local! indentation:step 3))
    (editing-test/scene:run editing:shift-right)
    (check-equal? "   ab\nc" (editing-test/scene:text))))

(test "editing:shift-keymap binds < and > to shift-left and shift-right, and repeats"
  (check-equal? (list editing:shift-left editing:shift-right)
                (map (lambda (key) (tables:ref editing:shift-keymap key #f)) '("<" ">")))
  (check (tables:ref keys:repeat-keymaps editing:shift-keymap #f)))

(test "shift-left refuses, changing nothing, when a line holding more than blanks is indented less than the count"
  (show-levelled! "@    a\n  b|")
  (check-equal? '((editing:shift-left "can't shift all lines enough"))
                (editing-test/scene:reports-during (lambda () (editing-test/scene:run editing:shift-left))))
  (check-equal? "    a\n  b" (editing-test/scene:text))
  (check-equal? '(#t #t) (map (lambda (c) (tables:ref commands:region-commands c #f)) (list editing:shift-left editing:shift-right))))

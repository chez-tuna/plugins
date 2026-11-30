(import (tuna) (test) (test-user) (makefile) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (comment) (options) (editing) (hooks) (keys)
        (treesit-test) (editing-test scene) (sexp-test scene))

(define (in-makefile marked keys)
  (sexp-test/scene:show-in! makefile:mode marked)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(test "makefile:mode derives from prog:mode, with the lighter Makefile, and edits the language makefile"
  (check-equal? (list makefile:mode prog:mode) (modes:ancestry makefile:mode))
  (check-equal? '("Makefile" "makefile") (list (modes:lighter makefile:mode) (languages:of makefile:mode))))

(test "the mode is chosen for Makefile, makefile, GNUmakefile and names ending .mk, .mak and .make, and for a #! line naming make"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list makefile:mode makefile:mode makefile:mode makefile:mode makefile:mode makefile:mode #f)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/p/Makefile" "/p/makefile" "/p/GNUmakefile" "/p/rules.mk" "/p/x.mak" "/p/x.make" "/p/Makefile.am"))))
  (check-equal? makefile:mode (auto-mode:by-interpreter (buffers:make (buffers:free-name "s") "#!/usr/bin/make -f\n") "s")))

(test "the grammar is tree-sitter-make at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "make")])
    (check-equal? (list "make" url revision)
                  (list (languages:grammar-name makefile:make) (languages:grammar-url makefile:make)
                        (languages:grammar-commit makefile:make)))))

(test "TAB inserts a tab at the cursor wherever it is on the line, and on a recipe line keeps the recipe's tab, as Emacs's makefile-mode"
  (check-equal? "all:\n\t|" (in-makefile "all:\n|" "TAB"))
  (check-equal? "all:\n\techo\t| hi" (in-makefile "all:\n\techo| hi" "TAB"))
  (check-equal? "all:\n\t\t|\techo hi" (in-makefile "all:\n\t|\techo hi" "TAB")))

(test "TAB with a prefix number inserts that many tabs, as Emacs's insert-tab takes TAB's argument"
  (check-equal? "all:\n\t\t|" (in-makefile "all:\n|" "M-2 TAB")))

(test "TAB inserts tabs whatever editing:tab-always-indent says, as Emacs's makefile-mode makes it"
  (for-each
    (lambda (always)
      (options:set! editing:tab-always-indent always)
      (check-equal? "all:\n\techo\t| hi" (in-makefile "all:\n\techo| hi" "TAB"))
      (check-equal? "all:\n\t|" (in-makefile "all:\n|" "TAB")))
    (list 'complete #f #t))
  (options:unset! editing:tab-always-indent))

(test "TAB with a region types a tab at the cursor; C-M-\\ leaves the region's lines as they are"
  (check-equal? "all:\n\techo hi\n  x\t|" (in-makefile "all:\n\te@cho hi\n  x|" "TAB"))
  (check-equal? "all:\n\techo hi\n  x|" (in-makefile "all:\n\te@cho hi\n  x|" "C-M-\\")))

(test "M-- TAB and M-0 TAB change nothing, the buffer's version included, as Emacs's insert-tab with such a count"
  (for-each
    (lambda (keys)
      (let* ([b (sexp-test/scene:show-in! makefile:mode "all:\n\techo| hi")] [version (buffers:version b)])
        (check-equal? '() (editing-test/scene:press-reports! keys))
        (check-equal? "all:\n\techo| hi" (sexp-test/scene:shown))
        (check-equal? version (buffers:version b))))
    '("M-- TAB" "M-0 TAB")))

(test "TAB is makefile:keymap's, so a Makefile's TAB never runs editing:tab-functions"
  (let* ([calls 0] [entry (lambda () (set! calls (+ calls 1)) #t)])
    (options:set! editing:tab-always-indent 'complete)
    (hooks:add! editing:tab-functions entry -1)
    (in-makefile "all:\n\techo hi|" "TAB")
    (hooks:remove! editing:tab-functions entry)
    (options:unset! editing:tab-always-indent)
    (check-equal? 0 calls)
    (check-equal? editing:insert-tab (keys:lookup-in (list makefile:keymap) "TAB"))))

(test "RET after a recipe line starts the new line at column 0, as Emacs's makefile-mode; TAB then gives it its tab"
  (check-equal? "all:\n\techo hi\n|" (in-makefile "all:\n\techo hi|" "RET"))
  (check-equal? "all:\n\techo hi\n\t|" (in-makefile "all:\n\techo hi|" "RET TAB")))

(test "M-; on an empty line writes the language's comment start, #"
  (check-equal? "all:\n# |" (in-makefile "all:\n|" "M-;")))

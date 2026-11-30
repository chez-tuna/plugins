(import (tuna) (test) (test-user) (ini) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer ini:mode) (document:from-datum text)))))

(test "ini:mode derives from prog:mode, with the lighter INI, and edits the language ini"
  (check-equal? (list ini:mode prog:mode) (modes:ancestry ini:mode))
  (check-equal? '("INI" "ini") (list (modes:lighter ini:mode) (languages:of ini:mode))))

(test "the mode is chosen for .ini, .cfg and .desktop files, .editorconfig and the AWS command's configuration"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (make-list 6 ini:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/p/php.ini" "/p/setup.cfg" "/a/tuna.desktop" "/p/.editorconfig" "/h/.aws/config" "/h/.aws/credentials")))))

(test "the grammar is tree-sitter-ini at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "ini")])
    (check-equal? (list "ini" url revision)
                  (list (languages:grammar-name ini:ini) (languages:grammar-url ini:ini) (languages:grammar-commit ini:ini)))))

(test "# and ; start comments; a section's name is in brackets"
  (check-equal? '((comment "; a") (comment "# b") (open "[") (atom "core") (close "]") (atom "x") (atom "=") (string "\"y\""))
                (lexemes "; a\n# b\n[core]\nx = \"y\"")))

(test "M-; on an empty line writes a # comment"
  (sexp-test/scene:show-in! ini:mode "[core]\n|")
  (test-user:press! "M-;")
  (check-equal? "[core]\n# |" (sexp-test/scene:shown)))

(test "no language server is named for INI"
  (check-equal? #f (tables:ref lsp:language-servers "ini" #f)))

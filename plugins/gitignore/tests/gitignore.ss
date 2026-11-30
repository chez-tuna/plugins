(import (tuna) (test) (test-user) (gitignore) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer gitignore:mode) (document:from-datum text)))))

(test "gitignore:mode derives from prog:mode, with the lighter Gitignore, and edits the language gitignore"
  (check-equal? (list gitignore:mode prog:mode) (modes:ancestry gitignore:mode))
  (check-equal? '("Gitignore" "gitignore") (list (modes:lighter gitignore:mode) (languages:of gitignore:mode))))

(test "the mode is chosen for .gitignore, a repository's info/exclude and the user's git/ignore, and not for another exclude"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list gitignore:mode gitignore:mode gitignore:mode #f)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/p/.gitignore" "/p/.git/info/exclude" "/h/.config/git/ignore" "/p/info/exclude")))))

(test "the grammar is tree-sitter-gitignore at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "gitignore")])
    (check-equal? (list "gitignore" url revision)
                  (list (languages:grammar-name gitignore:gitignore) (languages:grammar-url gitignore:gitignore)
                        (languages:grammar-commit gitignore:gitignore)))))

(test "# starts a comment; a character class is a bracket pair"
  (check-equal? '((comment "# out") (atom "*.o") (atom "x") (open "[") (atom "a-z") (close "]"))
                (lexemes "# out\n*.o\nx[a-z]")))

(test "M-; on an empty line writes a # comment"
  (sexp-test/scene:show-in! gitignore:mode "*.o\n|")
  (test-user:press! "M-;")
  (check-equal? "*.o\n# |" (sexp-test/scene:shown)))

(test "no language server is named for gitignore"
  (check-equal? #f (tables:ref lsp:language-servers "gitignore" #f)))

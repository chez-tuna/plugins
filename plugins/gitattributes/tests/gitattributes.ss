(import (tuna) (test) (test-user) (gitattributes) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (comment) (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer gitattributes:mode) (document:from-datum text)))))

(test "gitattributes:mode derives from prog:mode, with the lighter Gitattributes, and edits the language gitattributes"
  (check-equal? (list gitattributes:mode prog:mode) (modes:ancestry gitattributes:mode))
  (check-equal? '("Gitattributes" "gitattributes") (list (modes:lighter gitattributes:mode) (languages:of gitattributes:mode))))

(test "the mode is chosen for .gitattributes, a repository's info/attributes and the user's git/attributes"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (make-list 3 gitattributes:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/p/.gitattributes" "/p/.git/info/attributes" "/h/.config/git/attributes")))))

(test "the grammar is tree-sitter-gitattributes at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "gitattributes")])
    (check-equal? (list "gitattributes" url revision)
                  (list (languages:grammar-name gitattributes:gitattributes) (languages:grammar-url gitattributes:gitattributes)
                        (languages:grammar-commit gitattributes:gitattributes)))))

(test "# starts a comment and a quoted pattern is a string"
  (check-equal? '((comment "# eol") (string "\"a b\"") (atom "binary")) (lexemes "# eol\n\"a b\" binary")))

(test "M-; on an empty line writes a # comment"
  (sexp-test/scene:show-in! gitattributes:mode "* text=auto\n|")
  (test-user:press! "M-;")
  (check-equal? "* text=auto\n# |" (sexp-test/scene:shown)))

(test "no language server is named for gitattributes"
  (check-equal? #f (tables:ref lsp:language-servers "gitattributes" #f)))

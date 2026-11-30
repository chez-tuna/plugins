(import (tuna) (test) (test-user) (nix) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (syntax-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer nix:mode) (document:from-datum text)))))

(test "nix:mode derives from prog:mode, with the lighter Nix, and edits the language nix"
  (check-equal? (list nix:mode prog:mode) (modes:ancestry nix:mode))
  (check-equal? '("Nix" "nix") (list (modes:lighter nix:mode) (languages:of nix:mode))))

(test "the mode is chosen for names ending .nix"
  (check-equal? nix:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/p/flake.nix")))

(test "the grammar is tree-sitter-nix at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "nix")])
    (check-equal? (list "nix" url revision)
                  (list (languages:grammar-name nix:nix) (languages:grammar-url nix:nix) (languages:grammar-commit nix:nix)))))

(test "an indented string runs across lines, a # in a string is no comment, and # and /* */ are comments"
  (check-equal? '((atom "a") (atom "=") (string "''\n  x # y\n''") (atom ";") (comment "# c") (comment "/* d */"))
                (lexemes "a = ''\n  x # y\n''; # c\n/* d */"))
  (check-equal? '((string "\"a\\\"b\"")) (lexemes "\"a\\\"b\"")))

(test "symbols hold - and ', so the symbol at point is a whole attribute name"
  (let ([b (buffers:make (buffers:free-name "s.nix") "x = pkgs.clang-tools';")])
    (modes:set-major-mode nix:mode b)
    (check-equal? "clang-tools'"
                  (call-with-values (lambda () (syntax:symbol-bounds b (syntax-test:after b "clang-t")))
                    (lambda (s e) (syntax-test:between b s e))))))

(test "M-; on an empty line writes a # comment"
  (sexp-test/scene:show-in! nix:mode "{ }\n|")
  (test-user:press! "M-;")
  (check-equal? "{ }\n# |" (sexp-test/scene:shown)))

(test "nil, rnix-lsp and nixd serve Nix, the first found"
  (check-equal? (list (list lsp:nil-ls lsp:rnix-lsp lsp:nixd)) (tables:ref lsp:language-servers "nix" #f)))

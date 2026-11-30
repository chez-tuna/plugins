(import (tuna) (test) (test-user) (rust) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer rust:mode) (document:from-datum text)))))

(test "rust:mode derives from prog:mode, with the lighter Rust, and edits the language rust"
  (check-equal? (list rust:mode prog:mode) (modes:ancestry rust:mode))
  (check-equal? '("Rust" "rust") (list (modes:lighter rust:mode) (languages:of rust:mode))))

(test "the mode is chosen for names ending .rs"
  (check-equal? rust:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/p/main.rs")))

(test "the grammar is tree-sitter-rust at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "rust")])
    (check-equal? (list "rust" url revision)
                  (list (languages:grammar-name rust:rust) (languages:grammar-url rust:rust) (languages:grammar-commit rust:rust)))))

(test "a lifetime's ' opens no string, so the brackets after it still pair; a string runs across lines"
  (check-equal? '((atom "&'a") (atom "str") (open "{") (close "}")) (lexemes "&'a str { }"))
  (check-equal? '((string "\"a\\\"\nb\"") (comment "// c") (comment "/* d */")) (lexemes "\"a\\\"\nb\" // c\n/* d */")))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! rust:mode "let x = 1;\n|")
  (test-user:press! "M-;")
  (check-equal? "let x = 1;\n// |" (sexp-test/scene:shown)))

(test "rust-analyzer serves Rust"
  (check-equal? (list lsp:rust-analyzer) (tables:ref lsp:language-servers "rust" #f)))

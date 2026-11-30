(import (tuna) (test) (test-user) (typst) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer typst:mode) (document:from-datum text)))))

(test "typst:mode derives from prog:mode, with the lighter Typst, and edits the language typst"
  (check-equal? (list typst:mode prog:mode) (modes:ancestry typst:mode))
  (check-equal? '("Typst" "typst") (list (modes:lighter typst:mode) (languages:of typst:mode))))

(test "the mode is chosen for names ending .typ"
  (check-equal? typst:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/p/resume.typ")))

(test "the grammar is tree-sitter-typst at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "typst")])
    (check-equal? (list "typst" url revision)
                  (list (languages:grammar-name typst:typst) (languages:grammar-url typst:typst)
                        (languages:grammar-commit typst:typst)))))

(test "an apostrophe in prose opens nothing; a string takes escapes; // and /* */ are comments"
  (check-equal? '((atom "It's") (open "[") (atom "x") (close "]") (comment "// a") (comment "/* b */"))
                (lexemes "It's [x] // a\n/* b */"))
  (check-equal? '((atom "#let") (atom "a") (atom "=") (string "\"b\\\"c\"")) (lexemes "#let a = \"b\\\"c\"")))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! typst:mode "= Title\n|")
  (test-user:press! "M-;")
  (check-equal? "= Title\n// |" (sexp-test/scene:shown)))

(test "tinymist serves Typst"
  (check-equal? (list lsp:tinymist) (tables:ref lsp:language-servers "typst" #f)))

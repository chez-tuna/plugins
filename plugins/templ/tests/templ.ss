(import (tuna) (test) (test-user) (templ) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer templ:mode) (document:from-datum text)))))

(test "templ:mode derives from prog:mode, with the lighter Templ, and edits the language templ"
  (check-equal? (list templ:mode prog:mode) (modes:ancestry templ:mode))
  (check-equal? '("Templ" "templ") (list (modes:lighter templ:mode) (languages:of templ:mode))))

(test "the mode is chosen for names ending .templ"
  (check-equal? templ:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/p/views/hello.templ")))

(test "the grammar is tree-sitter-templ at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "templ")])
    (check-equal? (list "templ" url revision)
                  (list (languages:grammar-name templ:templ) (languages:grammar-url templ:templ)
                        (languages:grammar-commit templ:templ)))))

(test "an apostrophe after a letter in a component's text opens nothing, where a Go rune is a string; Go's and HTML's comments are comments"
  (check-equal? '((atom "<p>Don't") (atom "go</p>") (atom "r") (atom ":=") (string "'\\''"))
                (lexemes "<p>Don't go</p>\nr := '\\''"))
  (check-equal? '((comment "// a") (comment "/* b */") (comment "<!-- c -->")) (lexemes "// a\n/* b */\n<!-- c -->")))

(test "templ buffers indent with tabs, as templ fmt writes them"
  (sexp-test/scene:show-in! templ:mode "templ A() {\n\t<p>x</p>|")
  (test-user:press! "RET")
  (check-equal? "templ A() {\n\t<p>x</p>\n\t|" (sexp-test/scene:shown)))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! templ:mode "package views\n|")
  (test-user:press! "M-;")
  (check-equal? "package views\n// |" (sexp-test/scene:shown)))

(test "templ lsp serves templ"
  (check-equal? (list lsp:templ) (tables:ref lsp:language-servers "templ" #f)))

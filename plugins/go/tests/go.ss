(import (tuna) (test) (test-user) (go) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (indentation) (comment) (lsp) (treesit-test) (sexp-test scene))

(define (in-go marked keys)
  (sexp-test/scene:show-in! go:mode marked)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(define (lexemes mode text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer mode) (document:from-datum text)))))

(test "go:mode, go:mod-mode and go:work-mode derive from prog:mode and edit the languages go, go.mod and go.work"
  (check-equal? (list (list go:mode prog:mode) (list go:mod-mode prog:mode) (list go:work-mode prog:mode))
                (map modes:ancestry (list go:mode go:mod-mode go:work-mode)))
  (check-equal? '(("Go" "go") ("Go Mod" "go.mod") ("Go Work" "go.work"))
                (map (lambda (m) (list (modes:lighter m) (languages:of m))) (list go:mode go:mod-mode go:work-mode))))

(test "names ending .go choose go:mode, and the files go.mod and go.work their own modes; go.sum is none of them"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list go:mode go:mod-mode go:work-mode #f)
                  (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/main.go" "/p/go.mod" "/p/go.work" "/p/go.sum")))))

(test "the grammars are tree-sitter-go, tree-sitter-go-mod and tree-sitter-go-work at the revisions nvim-treesitter's queries were written for"
  (for-each
    (lambda (name grammar)
      (let-values ([(url revision) (treesit-test:nvim-treesitter-pin name)])
        (check-equal? (list name url revision)
                      (list (languages:grammar-name grammar) (languages:grammar-url grammar) (languages:grammar-commit grammar)))))
    '("go" "gomod" "gowork")
    (list go:go go:gomod go:gowork)))

(test "a raw string runs across lines and takes no escape; a rune and an interpreted string take escapes; // and /* */ are comments"
  (check-equal? '((atom "x") (atom ":=") (string "`a\\`") (atom "+") (string "`\nb`")) (lexemes go:mode "x := `a\\` + `\nb`"))
  (check-equal? '((string "'\\''") (string "\"a\\\"b\"") (comment "// c") (comment "/* d */"))
                (lexemes go:mode "'\\'' \"a\\\"b\" // c\n/* d */")))

(test "go.mod and go.work have // comments and quoted paths"
  (check-equal? '((atom "module") (atom "example.com/m") (comment "// c")) (lexemes go:mod-mode "module example.com/m // c"))
  (check-equal? '((atom "use") (open "(") (string "\"./a\"") (close ")")) (lexemes go:work-mode "use (\n\t\"./a\"\n)")))

(test "every Go mode indents with tabs, as gofmt"
  (for-each
    (lambda (m)
      (let ([b (buffers:make (buffers:free-name "t") "")])
        (modes:set-major-mode m b)
        (check-equal? #t (buffers:with-buffer b (indentation:use-tabs?)))))
    (list go:mode go:mod-mode go:work-mode))
  (check-equal? "func f() {\n\tx := 1\n\t|" (in-go "func f() {\n\tx := 1|" "RET")))

(test "M-; on an empty line writes a // comment"
  (check-equal? "x := 1\n// |" (in-go "x := 1\n|" "M-;")))

(test "gopls serves Go, go.mod and go.work"
  (check-equal? (list (list lsp:gopls) (list lsp:gopls) (list lsp:gopls))
                (map (lambda (language) (tables:ref lsp:language-servers language #f)) '("go" "go.mod" "go.work"))))

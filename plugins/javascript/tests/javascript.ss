(import (tuna) (test) (test-user) (javascript) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (comment) (lsp) (treesit-test) (syntax-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer javascript:mode) (document:from-datum text)))))

(test "javascript:mode derives from prog:mode, with the lighter JavaScript, and edits the language javascript"
  (check-equal? (list javascript:mode prog:mode) (modes:ancestry javascript:mode))
  (check-equal? '("JavaScript" "javascript") (list (modes:lighter javascript:mode) (languages:of javascript:mode))))

(test "the mode is chosen for names ending .js, .mjs, .cjs and .jsx, and a #! line naming node"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (make-list 4 javascript:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/a.js" "/p/a.mjs" "/p/a.cjs" "/p/a.jsx"))))
  (check-equal? javascript:mode
                (auto-mode:by-interpreter (buffers:make (buffers:free-name "s") "#!/usr/bin/env node\n") "s")))

(test "the grammar is tree-sitter-javascript at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "javascript")])
    (check-equal? (list "javascript" url revision)
                  (list (languages:grammar-name javascript:javascript) (languages:grammar-url javascript:javascript)
                        (languages:grammar-commit javascript:javascript)))))

(test "a template string runs across lines; quoted strings take escapes; // and /* */ are comments"
  (check-equal? '((string "`a\n${b}`") (string "'c\\'d'") (string "\"e\"") (comment "// f") (comment "/* g */"))
                (lexemes "`a\n${b}` 'c\\'d' \"e\" // f\n/* g */")))

(test "an apostrophe in JSX text follows a letter and opens nothing, so the brackets around the element still pair"
  (check-equal? '((atom "return") (open "(") (atom "<p>Don't</p>") (close ")") (atom ";"))
                (lexemes "return (<p>Don't</p>);")))

(test "symbols hold $ and _, so the symbol at point is a whole name"
  (let ([b (buffers:make (buffers:free-name "s.js") "const $el_1 = 2;")])
    (modes:set-major-mode javascript:mode b)
    (check-equal? "$el_1"
                  (call-with-values (lambda () (syntax:symbol-bounds b (syntax-test:after b "$e")))
                    (lambda (s e) (syntax-test:between b s e))))))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! javascript:mode "let x;\n|")
  (test-user:press! "M-;")
  (check-equal? "let x;\n// |" (sexp-test/scene:shown)))

(test "typescript-language-server serves JavaScript, after rass"
  (check-equal? (list (list lsp:rass-ts lsp:typescript-language-server)) (tables:ref lsp:language-servers "javascript" #f)))

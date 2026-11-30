(import (tuna) (test) (test-user) (typescript) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (comment) (lsp) (treesit-test) (sexp-test scene))

(define (lexemes mode text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer mode) (document:from-datum text)))))

(test "typescript:mode edits TypeScript and its child tsx-mode TypeScript with JSX"
  (check-equal? (list typescript:mode prog:mode) (modes:ancestry typescript:mode))
  (check-equal? (list typescript:tsx-mode typescript:mode prog:mode) (modes:ancestry typescript:tsx-mode))
  (check-equal? '("TypeScript" "typescript" "TSX" "typescriptreact")
                (list (modes:lighter typescript:mode) (languages:of typescript:mode)
                      (modes:lighter typescript:tsx-mode) (languages:of typescript:tsx-mode))))

(test "names ending .ts, .mts and .cts choose TypeScript, .tsx TSX, and a #! line naming deno, bun or ts-node TypeScript"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list typescript:mode typescript:mode typescript:mode typescript:tsx-mode)
                  (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/a.ts" "/p/a.mts" "/p/a.cts" "/p/a.tsx"))))
  (check-equal? (make-list 3 typescript:mode)
                (map (lambda (line) (auto-mode:by-interpreter (buffers:make (buffers:free-name "s") line) "s"))
                     '("#!/usr/bin/env -S deno run\n" "#!/usr/bin/env bun\n" "#!/usr/bin/env ts-node\n"))))

(test "the grammars are tree-sitter-typescript's two, each in its folder, at the revision nvim-treesitter's queries were written for"
  (for-each
    (lambda (name grammar)
      (let-values ([(url revision) (treesit-test:nvim-treesitter-pin name)])
        (check-equal? (list name url revision name)
                      (list (languages:grammar-name grammar) (languages:grammar-url grammar) (languages:grammar-commit grammar)
                            (languages:grammar-location grammar)))))
    '("typescript" "tsx")
    (list typescript:typescript typescript:tsx)))

(test "a template string runs across lines; quoted strings take escapes; // and /* */ are comments, in both modes"
  (for-each
    (lambda (mode)
      (check-equal? '((string "`a\n${b}`") (string "'c\\'d'") (comment "// e") (comment "/* f */"))
                    (lexemes mode "`a\n${b}` 'c\\'d' // e\n/* f */")))
    (list typescript:mode typescript:tsx-mode)))

(test "an apostrophe in TSX text follows a letter and opens nothing, so the brackets around the element still pair"
  (check-equal? '((atom "return") (open "(") (atom "<p>Don't</p>") (close ")") (atom ";"))
                (lexemes typescript:tsx-mode "return (<p>Don't</p>);")))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! typescript:tsx-mode "let x;\n|")
  (test-user:press! "M-;")
  (check-equal? "let x;\n// |" (sexp-test/scene:shown)))

(test "typescript-language-server serves TypeScript and TSX, after rass"
  (check-equal? (list (list (list lsp:rass-ts lsp:typescript-language-server)) (list (list lsp:rass-ts lsp:typescript-language-server)))
                (map (lambda (language) (tables:ref lsp:language-servers language #f)) '("typescript" "typescriptreact"))))

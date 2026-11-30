(import (tuna) (test) (test-user) (c) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer c:mode) (document:from-datum text)))))

(test "c:mode derives from prog:mode, with the lighter C, and edits the language c"
  (check-equal? (list c:mode prog:mode) (modes:ancestry c:mode))
  (check-equal? '("C" "c") (list (modes:lighter c:mode) (languages:of c:mode))))

(test "the mode is chosen for names ending .c and .h"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list c:mode c:mode) (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/main.c" "/p/main.h")))))

(test "the grammar is tree-sitter-c at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "c")])
    (check-equal? (list "c" url revision)
                  (list (languages:grammar-name c:c) (languages:grammar-url c:c) (languages:grammar-commit c:c)))))

(test "a character and a string take escapes; // and /* */ are comments, and a comment's quote opens nothing"
  (check-equal? '((string "'\\''") (string "\"a\\\"b\"") (comment "// it's") (comment "/* x\ny */"))
                (lexemes "'\\'' \"a\\\"b\" // it's\n/* x\ny */")))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! c:mode "int x;\n|")
  (test-user:press! "M-;")
  (check-equal? "int x;\n// |" (sexp-test/scene:shown)))

(test "clangd serves C, before ccls"
  (check-equal? (list (list lsp:clangd lsp:ccls)) (tables:ref lsp:language-servers "c" #f)))

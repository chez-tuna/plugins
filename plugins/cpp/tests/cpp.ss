(import (tuna) (test) (test-user) (cpp) (c) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (comment) (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer cpp:mode) (document:from-datum text)))))

(test "cpp:mode derives from prog:mode, with the lighter C++, and edits the language cpp"
  (check-equal? (list cpp:mode prog:mode) (modes:ancestry cpp:mode))
  (check-equal? '("C++" "cpp") (list (modes:lighter cpp:mode) (languages:of cpp:mode))))

(test "the mode is chosen for C++'s names, .C and .H among them, while .c and .h stay C"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list cpp:mode cpp:mode cpp:mode cpp:mode cpp:mode cpp:mode cpp:mode c:mode c:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/p/a.cc" "/p/a.cpp" "/p/a.hpp" "/p/a.cxx" "/p/a.c++" "/p/A.C" "/p/A.H" "/p/a.c" "/p/a.h")))))

(test "the grammar is tree-sitter-cpp at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "cpp")])
    (check-equal? (list "cpp" url revision)
                  (list (languages:grammar-name cpp:cpp) (languages:grammar-url cpp:cpp) (languages:grammar-commit cpp:cpp)))))

(test "a character and a string take escapes; // and /* */ are comments"
  (check-equal? '((string "'\\''") (string "\"a\\\"b\"") (comment "// c") (comment "/* d */"))
                (lexemes "'\\'' \"a\\\"b\" // c\n/* d */")))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! cpp:mode "int x;\n|")
  (test-user:press! "M-;")
  (check-equal? "int x;\n// |" (sexp-test/scene:shown)))

(test "clangd serves C++, before ccls"
  (check-equal? (list (list lsp:clangd lsp:ccls)) (tables:ref lsp:language-servers "cpp" #f)))

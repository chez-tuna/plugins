(import (tuna) (test) (test-user) (sql) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer sql:mode) (document:from-datum text)))))

(test "sql:mode derives from prog:mode, with the lighter SQL, and edits the language sql"
  (check-equal? (list sql:mode prog:mode) (modes:ancestry sql:mode))
  (check-equal? '("SQL" "sql") (list (modes:lighter sql:mode) (languages:of sql:mode))))

(test "the mode is chosen for names ending .sql"
  (check-equal? sql:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/p/schema.sql")))

(test "the grammar is tree-sitter-sql at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "sql")])
    (check-equal? (list "sql" url revision)
                  (list (languages:grammar-name sql:sql) (languages:grammar-url sql:sql) (languages:grammar-commit sql:sql)))))

(test "a doubled quote in a string is two strings side by side, so the string still ends at its last quote; -- and /* */ are comments"
  (check-equal? '((atom "x") (atom "=") (string "'it'") (string "'s'") (comment "-- a") (comment "/* b\n*/"))
                (lexemes "x = 'it''s' -- a\n/* b\n*/"))
  (check-equal? '((string "\"Name\"") (open "(") (close ")")) (lexemes "\"Name\" ()")))

(test "M-; on an empty line writes a -- comment"
  (sexp-test/scene:show-in! sql:mode "SELECT 1;\n|")
  (test-user:press! "M-;")
  (check-equal? "SELECT 1;\n-- |" (sexp-test/scene:shown)))

(test "no language server is named for SQL"
  (check-equal? #f (tables:ref lsp:language-servers "sql" #f)))

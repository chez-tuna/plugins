(import (tuna) (test) (test-user) (kdl) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer kdl:mode) (document:from-datum text)))))

(test "kdl:mode derives from prog:mode, with the lighter KDL, and edits the language kdl"
  (check-equal? (list kdl:mode prog:mode) (modes:ancestry kdl:mode))
  (check-equal? '("KDL" "kdl") (list (modes:lighter kdl:mode) (languages:of kdl:mode))))

(test "the mode is chosen for names ending .kdl"
  (check-equal? kdl:mode (auto-mode:by-file-name (buffers:make (buffers:free-name "n") "") "/h/.config/niri/config.kdl")))

(test "the grammar is tree-sitter-kdl at the commit of the tag nvim-treesitter pins"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "kdl")])
    (check-equal? (list "kdl" url "v2.0.0" "e8ff98a113e175b84b92ec2096820517c1e10a66")
                  (list (languages:grammar-name kdl:kdl) (languages:grammar-url kdl:kdl) revision (languages:grammar-commit kdl:kdl)))))

(test "a multi-line string runs to its three quotes; // and /* */ are comments; children are in braces"
  (check-equal? '((atom "a") (string "\"\"\"\nx \" y\n\"\"\"") (atom "b") (open "{") (comment "// c") (comment "/* d */") (close "}"))
                (lexemes "a \"\"\"\nx \" y\n\"\"\" b { // c\n/* d */ }")))

(test "M-; on an empty line writes a // comment"
  (sexp-test/scene:show-in! kdl:mode "node 1\n|")
  (test-user:press! "M-;")
  (check-equal? "node 1\n// |" (sexp-test/scene:shown)))

(test "no language server is named for KDL"
  (check-equal? #f (tables:ref lsp:language-servers "kdl" #f)))

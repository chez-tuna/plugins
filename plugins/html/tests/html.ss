(import (tuna) (test) (test-user) (html) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (syntax-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer html:mode) (document:from-datum text)))))

(test "html:mode derives from prog:mode, with the lighter HTML, and edits the language html"
  (check-equal? (list html:mode prog:mode) (modes:ancestry html:mode))
  (check-equal? '("HTML" "html") (list (modes:lighter html:mode) (languages:of html:mode))))

(test "the mode is chosen for names ending .html, .htm, .xhtml and .shtml"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (make-list 4 html:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/a.html" "/p/a.htm" "/p/a.xhtml" "/p/a.shtml")))))

(test "the grammar is tree-sitter-html at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "html")])
    (check-equal? (list "html" url revision)
                  (list (languages:grammar-name html:html) (languages:grammar-url html:html) (languages:grammar-commit html:html)))))

(test "a tag's angle brackets pair; quoted values are strings, an apostrophe after a letter is none, and <!-- --> is a comment"
  (check-equal? '((open "<") (atom "a") (atom "href=") (string "'/x'") (close ">") (atom "Don't") (open "<") (atom "/a") (close ">")
                  (comment "<!-- c\n-->"))
                (lexemes "<a href='/x'>Don't</a> <!-- c\n-->"))
  (check-equal? '((open "<") (atom "p") (atom "class=") (string "\"a b\"") (close ">")) (lexemes "<p class=\"a b\">")))

(test "the sexp after a tag's start is the whole tag"
  (let ([b (buffers:make (buffers:free-name "q.html") "<a href=\"x\">y</a>")])
    (modes:set-major-mode html:mode b)
    (check-equal? (syntax-test:after b "\"x\">") (syntax:sexp-after b 0))))

(test "M-; on an empty line writes a <!-- --> comment, the cursor between its ends"
  (sexp-test/scene:show-in! html:mode "<p>x</p>\n|")
  (test-user:press! "M-;")
  (check-equal? "<p>x</p>\n<!-- | -->" (sexp-test/scene:shown)))

(test "vscode-html-language-server serves HTML, before html-languageserver"
  (check-equal? (list (list lsp:vscode-html-language-server lsp:html-languageserver)) (tables:ref lsp:language-servers "html" #f)))

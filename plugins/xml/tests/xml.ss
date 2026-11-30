(import (tuna) (test) (test-user) (xml) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (syntax-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer xml:mode) (document:from-datum text)))))

(test "xml:mode derives from prog:mode, with the lighter XML, and edits the language xml"
  (check-equal? (list xml:mode prog:mode) (modes:ancestry xml:mode))
  (check-equal? '("XML" "xml") (list (modes:lighter xml:mode) (languages:of xml:mode))))

(test "the mode is chosen for .xml and the formats written in XML"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (make-list 6 xml:mode)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/p/pom.xml" "/p/icon.svg" "/p/feed.rss" "/p/Info.plist" "/p/x.xsd" "/p/App.csproj")))))

(test "the grammar is tree-sitter-xml's XML, in its folder, at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "xml")])
    (check-equal? (list "xml" url revision "xml")
                  (list (languages:grammar-name xml:xml) (languages:grammar-url xml:xml) (languages:grammar-commit xml:xml)
                        (languages:grammar-location xml:xml)))))

(test "a tag's angle brackets pair; an apostrophe after a letter opens nothing; a CDATA section is text, its brackets none"
  (check-equal? '((open "<") (atom "a") (atom "x=") (string "'1'") (close ">") (atom "Don't") (string "<![CDATA[<b>]]>") (open "<")
                  (atom "/a") (close ">") (comment "<!-- c -->"))
                (lexemes "<a x='1'>Don't<![CDATA[<b>]]></a><!-- c -->")))

(test "the sexp after a tag's start is the whole tag"
  (let ([b (buffers:make (buffers:free-name "q.xml") "<a x=\"1\">y</a>")])
    (modes:set-major-mode xml:mode b)
    (check-equal? (syntax-test:after b "\"1\">") (syntax:sexp-after b 0))))

(test "M-; on an empty line writes a <!-- --> comment, the cursor between its ends"
  (sexp-test/scene:show-in! xml:mode "<a/>\n|")
  (test-user:press! "M-;")
  (check-equal? "<a/>\n<!-- | -->" (sexp-test/scene:shown)))

(test "no language server is named for XML"
  (check-equal? #f (tables:ref lsp:language-servers "xml" #f)))

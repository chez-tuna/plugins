(import (tuna) (test) (test-user) (lua) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables) (comment)
        (lsp) (treesit-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer lua:mode) (document:from-datum text)))))

(test "lua:mode derives from prog:mode, with the lighter Lua, and edits the language lua"
  (check-equal? (list lua:mode prog:mode) (modes:ancestry lua:mode))
  (check-equal? '("Lua" "lua") (list (modes:lighter lua:mode) (languages:of lua:mode))))

(test "the mode is chosen for names ending .lua and .rockspec, and a #! line naming lua or luajit"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list lua:mode lua:mode) (map (lambda (name) (auto-mode:by-file-name b name)) '("/p/init.lua" "/p/x.rockspec"))))
  (check-equal? (list lua:mode lua:mode)
                (map (lambda (line) (auto-mode:by-interpreter (buffers:make (buffers:free-name "s") line) "s"))
                     '("#!/usr/bin/env lua\n" "#!/usr/bin/luajit\n"))))

(test "the grammar is tree-sitter-lua at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "lua")])
    (check-equal? (list "lua" url revision)
                  (list (languages:grammar-name lua:lua) (languages:grammar-url lua:lua) (languages:grammar-commit lua:lua)))))

(test "--[[ starts a comment that runs to ]], -- one that ends with its line, and [[ a string across lines"
  (check-equal? '((comment "--[[ a\nb ]]") (atom "x") (comment "-- c") (string "[[d\ne]]") (string "'f\\'g'"))
                (lexemes "--[[ a\nb ]] x -- c\n[[d\ne]] 'f\\'g'")))

(test "M-; on an empty line writes a -- comment"
  (sexp-test/scene:show-in! lua:mode "local x\n|")
  (test-user:press! "M-;")
  (check-equal? "local x\n-- |" (sexp-test/scene:shown)))

(test "lua-language-server serves Lua, before lua-lsp"
  (check-equal? (list (list lsp:lua-language-server lsp:lua-lsp)) (tables:ref lsp:language-servers "lua" #f)))

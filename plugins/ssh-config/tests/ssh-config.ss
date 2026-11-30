(import (tuna) (test) (test-user) (ssh-config) (languages) (modes) (prog) (auto-mode) (syntax) (buffers) (document) (tables)
        (comment) (lsp) (treesit-test) (syntax-test) (sexp-test scene))

(define (lexemes text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer ssh-config:mode) (document:from-datum text)))))

(test "ssh-config:mode derives from prog:mode, with the lighter SSH Config, and edits the language ssh_config"
  (check-equal? (list ssh-config:mode prog:mode) (modes:ancestry ssh-config:mode))
  (check-equal? '("SSH Config" "ssh_config") (list (modes:lighter ssh-config:mode) (languages:of ssh-config:mode))))

(test "the mode is chosen for ~/.ssh/config, /etc/ssh/ssh_config and the .conf files they include, and not for another config"
  (let ([b (buffers:make (buffers:free-name "n") "")])
    (check-equal? (list ssh-config:mode ssh-config:mode ssh-config:mode ssh-config:mode #f)
                  (map (lambda (name) (auto-mode:by-file-name b name))
                       '("/h/.ssh/config" "/etc/ssh/ssh_config" "/h/.ssh/config.d/work.conf" "/etc/ssh/ssh_config.d/a.conf"
                         "/p/config")))))

(test "the grammar is tree-sitter-ssh-config at the revision nvim-treesitter's queries were written for"
  (let-values ([(url revision) (treesit-test:nvim-treesitter-pin "ssh_config")])
    (check-equal? (list "ssh_config" url revision)
                  (list (languages:grammar-name ssh-config:ssh_config) (languages:grammar-url ssh-config:ssh_config)
                        (languages:grammar-commit ssh-config:ssh_config)))))

(test "# starts a comment and a quoted value is a string"
  (check-equal? '((comment "# w") (atom "Host") (atom "*.example.com") (atom "ProxyCommand") (string "\"ssh -W %h\""))
                (lexemes "# w\nHost *.example.com\n  ProxyCommand \"ssh -W %h\"")))

(test "symbols hold the characters of host patterns, so the symbol at point is a whole pattern"
  (let ([b (buffers:make (buffers:free-name "config") "Host *.example-1.com")])
    (modes:set-major-mode ssh-config:mode b)
    (check-equal? "*.example-1.com"
                  (call-with-values (lambda () (syntax:symbol-bounds b (syntax-test:after b "*.ex")))
                    (lambda (s e) (syntax-test:between b s e))))))

(test "M-; on an empty line writes a # comment"
  (sexp-test/scene:show-in! ssh-config:mode "Host a\n|")
  (test-user:press! "M-;")
  (check-equal? "Host a\n# |" (sexp-test/scene:shown)))

(test "no language server is named for the SSH configuration"
  (check-equal? #f (tables:ref lsp:language-servers "ssh_config" #f)))

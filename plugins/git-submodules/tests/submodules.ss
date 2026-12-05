(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (commands) (buffers) (views) (layout) (ui) (files) (transient)
        (git) (git-mode) (git-status) (git-submodules) (transient-test) (git-status-test) (git-submodules-test) (git-test repositories))

(options:set! git:command-log-size 1000)

(define repo (git-submodules-test:repository!))

(define git! git-submodules-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(test "o shows the submodule menu, each action described by the git command it runs"
  (git-status-test:press! "o")
  (check-equal? '("Submodule"
                  ("Arguments" ("- f" "Force" "--force") ("- r" "Recursive" "--recursive") ("- N" "Do not fetch" "--no-fetch")
                               ("- C" "Checkout tip" "--checkout") ("- R" "Rebase onto tip" "--rebase") ("- M" "Merge tip" "--merge")
                               ("- U" "Use upstream tip" "--remote"))
                  ("One module actions" ("a" "Add            git submodule add [--force]") ("r" "Register       git submodule init")
                                        ("p" "Populate       git submodule update --init [--recursive]")
                                        ("u" "Update         git submodule update [--force] [--no-fetch] [--remote] [--recursive] [--checkout|--rebase|--merge]")
                                        ("s" "Synchronize    git submodule sync [--recursive]") ("d" "Unpopulate     git submodule deinit [--force]")
                                        ("k" "Remove"))
                  ("Populated modules actions" ("l" "List modules") ("f" "Fetch modules")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "the fetch menu offers m, fetching the modules"
  (git-status-test:press! "f")
  (check (member '("m" "submodules") (assoc "Fetch" (cdr (transient-test:menu)))))
  (git-status-test:press! "C-g"))

(test "o d asks Unpopulate module among every module and runs git submodule deinit"
  (answer! "lib")
  (git-status-test:press! "o d")
  (check-equal? '("Unpopulate module: ") (asked))
  (check-equal? '("submodule" "deinit" "--" "lib") (git-submodules-test:last-command repo))
  (check (not (git-submodules-test:populated? "lib"))))

(test "o r and o p ask among the modules not checked out, and run git submodule init and update --init"
  (answer! "" "")
  (git-status-test:press! "o r")
  (git-status-test:press! "o p")
  (check-equal? '("Register module: " "Populate module: ") (asked))
  (check-equal? '(("submodule" "init" "--" "lib") ("submodule" "update" "--init" "--" "lib")) (git-submodules-test:commands-since repo (- (git-submodules-test:command-count repo) 2)))
  (check (git-submodules-test:populated? "lib")))

(test "o u and o s ask among the checked-out modules; the menu's arguments go to git"
  (answer! "lib2" "lib")
  (git-status-test:press! "o - f - N - r u")
  (git-status-test:press! "o s")
  (check-equal? '("Update module: " "Synchronize module: ") (asked))
  (check-equal? '(("submodule" "update" "--force" "--no-fetch" "--recursive" "--" "lib2") ("submodule" "sync" "--" "lib"))
                (git-submodules-test:commands-since repo (- (git-submodules-test:command-count repo) 2))))

(test "C-u o u asks Update N modules? over every checked-out module; n updates nothing"
  (answer! #f)
  (let ([n (git-submodules-test:command-count repo)])
    (check-equal? '((git-submodules "Abort")) (git-status-test:press-reporting! "o C-u u"))
    (check-equal? '("lib\nlib2\n\nUpdate 2 modules? ") (asked))
    (check-equal? '() (git-submodules-test:commands-since repo n)))
  (answer! #t)
  (git-status-test:press! "o C-u u")
  (asked)
  (check-equal? '("submodule" "update" "--" "lib" "lib2") (git-submodules-test:last-command repo)))

(test "o C-u r with one module that applies asks about it by name"
  (git! "submodule" "deinit" "-q" "--" "lib")
  (git-submodules-test:refresh! repo)
  (answer! #t)
  (git-status-test:press! "o C-u r")
  (check-equal? '("Register module lib? ") (asked))
  (check-equal? '("submodule" "init" "--" "lib") (git-submodules-test:last-command repo))
  (git! "submodule" "update" "-q" "--init" "--" "lib")
  (git-submodules-test:refresh! repo))

(test "C-u o p with every module checked out says No modules available"
  (check-equal? '((git-submodules "No modules available")) (git-status-test:press-reporting! "o C-u p"))
  (check-equal? '() (asked)))

(test "the dispatch menu lists o Submodule"
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:press! "?")
  (let ([groups (cdr (transient-test:menu))])
    (check (member '("o" "Submodule") (apply append (map (lambda (g) (if (string? (car g)) (cdr g) g)) groups)))))
  (git-status-test:press! "C-g"))

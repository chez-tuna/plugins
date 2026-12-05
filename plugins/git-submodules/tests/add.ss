(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (commands) (buffers) (views) (layout) (ui) (files) (transient)
        (git) (git-mode) (git-status) (git-submodules) (transient-test) (git-status-test) (git-submodules-test) (git-test repositories))

(options:set! git:command-log-size 1000)

(define repo (git-submodules-test:repository!))

(define git! git-submodules-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(hooks:add! git-status:sections git-submodules:section 85)

(define (drop-lib3!)
  (git! "commit" "-qm" "Add lib3 again")
  (git! "submodule" "deinit" "-q" "-f" "--" "vendor/lib3")
  (git! "rm" "-qf" "--" "vendor/lib3")
  (git! "commit" "-qm" "Drop lib3 again")
  (git-submodules-test:refresh! repo))

(test "o a asks the URL, the path with the URL's last name filled in, and the name, then adds the module and absorbs its git folder"
  (git-test/repositories:run! "" "sh" "-c" "git init -q -b main lib3 && cd lib3 && echo 3 > 3.txt && git add . && git commit -qm three")
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/vendor/lib3") "")
  (git-test/repositories:run! "" "mv" "lib3" "lib3.git")
  (git-status-test:take-folders!)
  (let ([n (git-submodules-test:command-count repo)])
    (git-status-test:press! "o a")
    (check-equal? '("Add submodule (remote url): " "Add submodules at path: " "Submodule name (default vendor/lib3): ") (asked))
    (check-equal? (list (list (git-submodules-test:path "repo/") "lib3")) (git-status-test:take-folders!))
    (test-runner:wait-until (lambda () (= (git-submodules-test:command-count repo) (+ n 2))))
    (git-status-test:settle!)
    (check-equal? (list (list "submodule" "add" "--name" "vendor/lib3" "--" (git-submodules-test:path "lib3.git") "vendor/lib3")
                        '("submodule" "absorbgitdirs" "vendor/lib3"))
                  (git-submodules-test:commands-since repo n)))
  (check (file-exists? (git-submodules-test:path "repo/.git/modules/vendor/lib3"))))

(test "o a whose git submodule add git refuses runs no absorbgitdirs"
  (answer! (git-submodules-test:path "nowhere.git") (git-submodules-test:path "repo/nowhere") "")
  (let ([n (git-submodules-test:command-count repo)])
    (git-status-test:press! "o a")
    (asked)
    (check-equal? (list (list "submodule" "add" "--name" "nowhere" "--" (git-submodules-test:path "nowhere.git") "nowhere")) (git-submodules-test:commands-since repo n))))

(test "o a asks for a URL and a module name with no whitespace"
  (answer! "a url")
  (check-equal? '((git-mode:read-word "Input contains whitespace")) (git-status-test:press-reporting! "o a"))
  (asked)
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/named") "a name")
  (let ([n (git-submodules-test:command-count repo)])
    (check-equal? '((git-mode:read-word "Input contains whitespace")) (git-status-test:press-reporting! "o a"))
    (check-equal? '() (git-submodules-test:commands-since repo n)))
  (asked))

(test "o a where the module's git folder is left from before asks whether to use, rename or trash it; t clones again"
  (git! "commit" "-qm" "Add lib3")
  (git! "submodule" "deinit" "-q" "-f" "--" "vendor/lib3")
  (git! "rm" "-qf" "--" "vendor/lib3")
  (git! "commit" "-qm" "Drop lib3")
  (git-submodules-test:refresh! repo)
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/vendor/lib3") "" "t")
  (let ([n (git-submodules-test:command-count repo)])
    (git-status-test:press! "o a")
    (check-equal? (list "Add submodule (remote url): " "Add submodules at path: " "Submodule name (default vendor/lib3): "
                        (string-append (git-submodules-test:path "repo/.git/modules/vendor/lib3") " already exists. "))
                  (asked))
    (test-runner:wait-until (lambda () (= (git-submodules-test:command-count repo) (+ n 2))))
    (git-status-test:settle!))
  (check (git-submodules-test:populated? "vendor/lib3")))

(test "o a where the module's git folder is left: r renames that folder aside and clones again"
  (drop-lib3!)
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/vendor/lib3") "" "r")
  (let ([n (git-submodules-test:command-count repo)])
    (git-status-test:press! "o a")
    (asked)
    (test-runner:wait-until (lambda () (= (git-submodules-test:command-count repo) (+ n 2))))
    (git-status-test:settle!))
  (check (exists (lambda (f) (and (> (string-length f) 5) (string=? "lib3-" (substring f 0 5))))
                 (directory-list (git-submodules-test:path "repo/.git/modules/vendor"))))
  (check (git-submodules-test:populated? "vendor/lib3")))

(test "o a where the module's git folder is left: u makes the working tree from it, then adds the module"
  (drop-lib3!)
  (answer! (git-submodules-test:path "lib3.git") (git-submodules-test:path "repo/vendor/lib3") "" "u")
  (let ([n (git-submodules-test:command-count repo)])
    (git-status-test:press! "o a")
    (asked)
    (test-runner:wait-until (lambda () (>= (git-submodules-test:command-count repo) (+ n 2))))
    (git-status-test:settle!))
  (check-equal? "gitdir: ../../.git/modules/vendor/lib3\n" (git-status-test:read-file "repo/vendor/lib3/.git"))
  (check-equal? "3\n" (git-status-test:read-file "repo/vendor/lib3/3.txt")))

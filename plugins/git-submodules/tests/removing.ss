(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (views) (ui) (git) (git-mode) (git-status) (git-submodules)
        (git-status-test) (git-submodules-test) (git-test repositories))

(define repo (git-submodules-test:repository!))

(define git! git-submodules-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(define (said) (git-status-test:take-said!))

(define (path name) (git-submodules-test:path name))

(define (gitdir? name) (file-exists? (path (string-append "repo/.git/modules/" name))))

(define (sane? folder)
  (guard (c [#t #f]) (git-test/repositories:git! folder "rev-parse" "HEAD") #t))

(test "o C-u k on a module not checked out whose name is not its path trashes its own git folder, never the one its path spells"
  (git! "mv" "lib" "vendor-lib")
  (git! "commit" "-qm" "Move lib")
  (git! "submodule" "add" "-q" "--name" "other" (path "lib2") "lib")
  (git! "commit" "-qm" "Add other at lib")
  (git! "submodule" "deinit" "-q" "--" "lib")
  (git-submodules-test:refresh! repo)
  (check (gitdir? "lib"))
  (check (gitdir? "other"))
  (answer! "lib" #t)
  (git-status-test:press! "o C-u k")
  (check-equal? '("Remove module: " "Trash gitdir of module lib? ") (asked))
  (check (gitdir? "lib"))
  (check (sane? "repo/vendor-lib"))
  (check (not (gitdir? "other"))))

(test "o C-u k on a module not checked out whose name is its path trashes its git folder"
  (git! "commit" "-qm" "Remove other")
  (git! "submodule" "deinit" "-q" "--" "lib2")
  (git-submodules-test:refresh! repo)
  (answer! "lib2" #t)
  (git-status-test:press! "o C-u k")
  (asked)
  (check (not (gitdir? "lib2")))
  (check (sane? "repo/vendor-lib")))

(test "a module .gitmodules does not name keeps the git folder its path would name, and Tuna says so"
  (git! "commit" "-qm" "Remove lib2")
  (git! "update-index" "--add" "--cacheinfo" (string-append "160000," (git-submodules-test:trimmed (utf8->string (git! "rev-parse" "HEAD:vendor-lib"))) ",orphan"))
  (git! "commit" "-qm" "Orphan")
  (git-test/repositories:run! "repo" "mkdir" "-p" ".git/modules/orphan")
  (git-test/repositories:write-file! "repo/.git/modules/orphan/kept" "kept\n")
  (git-submodules-test:refresh! repo)
  (said)
  (answer! "orphan" #t)
  (git-status-test:press! "o C-u k")
  (check-equal? '("Remove module: " "Trash gitdir of module orphan? ") (asked))
  (check (member "Leaving the git folder of module orphan: .gitmodules names no module at its path" (said)))
  (check (file-exists? (path "repo/.git/modules/orphan/kept"))))

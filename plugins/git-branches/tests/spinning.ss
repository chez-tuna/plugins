(import (tuna) (test) (test-user) (hooks) (git) (git-mode) (git-status) (git-branches) (editing) (git-status-test) (git-branches-test)
        (git-test repositories))

(define git! git-test/repositories:git!)

(git! "" "init" "-q" "--bare" "-b" "main" "origin.git")
(git! "" "clone" "-q" "origin.git" "clean")
(git! "clean" "config" "user.name" "Tuna")
(git! "clean" "config" "user.email" "tuna@example.org")
(git! "clean" "commit" "-q" "--allow-empty" "-m" "Pushed")
(git! "clean" "push" "-q" "-u" "origin" "main")
(git! "clean" "commit" "-q" "--allow-empty" "-m" "Unpushed")

(define repo (git:find-repository (git-test/repositories:path "clean")))

(git-status:show repo)
(git-status-test:settle!)

(define (rev name) (git-branches-test:out "clean" "rev-parse" name))

(test "b s moves the commits not pushed onto a new branch, checked out with no upstream, and moves the old one back to its merge base"
  (let ([tip (rev "main")])
    (git-branches-test:answer! "spun")
    (git-status-test:press! "b s")
    (check-equal? '("Spin off branch: ") (git-branches-test:take-asked!))
    (check-equal? (list "spun" tip (rev "origin/main") #f)
                  (list (git-branches-test:head "clean") (rev "spun") (rev "main") (git-branches-test:config "clean" "branch.spun.merge")))))

(test "with prefer-remote-upstream naming the branch spun off, the new branch tracks that branch's upstream"
  (git! "clean" "checkout" "-q" "main")
  (git! "clean" "commit" "-q" "--allow-empty" "-m" "Unpushed again")
  (let ([entry (git-branches:prefer-remote-upstream '("main"))])
    (hooks:add! git-branches:upstream-choosers entry)
    (git-branches-test:answer! "spun-tracking")
    (git-status-test:press! "b s")
    (hooks:remove! git-branches:upstream-choosers entry))
  (git-branches-test:take-asked!)
  (check-equal? "refs/heads/main" (git-branches-test:config "clean" "branch.spun-tracking.merge"))
  (git! "clean" "checkout" "-q" "spun"))

(test "b s naming a branch that exists is refused"
  (git-branches-test:answer! "spun")
  (check-equal? '((git-branches:spin-off "Cannot spin off spun.  It already exists")) (git-status-test:press-reporting! "b s"))
  (git-branches-test:take-asked!))

(test "b S spins out and stays on the branch; with uncommitted changes it says so and checks the new one out"
  (git! "clean" "commit" "-q" "--allow-empty" "-m" "Unpushed on spun")
  (git-branches-test:answer! "out")
  (git-status-test:press! "b S")
  (check-equal? '("spun" "Unpushed on spun\n") (list (git-branches-test:head "clean") (git-branches-test:out "clean" "log" "-1" "--format=%s" "out")))
  (git-test/repositories:write-file! "clean/dirty.txt" "x\n")
  (git! "clean" "add" "dirty.txt")
  (git-status-test:take-said!)
  (git-branches-test:answer! "out2")
  (git-status-test:press! "b S")
  (check-equal? '("out2" ("Staying on HEAD due to uncommitted changes")) (list (git-branches-test:head "clean") (git-status-test:take-said!)))
  (git-branches-test:take-asked!))

(test "b s with the region over unpushed commits moves the commits from the one fewest ahead onto the new branch"
  (git! "clean" "checkout" "-q" "-f" "main")
  (git! "clean" "reset" "-q" "--hard" "origin/main")
  (git! "clean" "commit" "-q" "--allow-empty" "-m" "First kept")
  (git! "clean" "commit" "-q" "--allow-empty" "-m" "Second moved")
  (git! "clean" "commit" "-q" "--allow-empty" "-m" "Third moved")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (let ([first (rev "main~2")] [tip (rev "main")])
    (git-status-test:go-to! (substring tip 0 7))
    (git-status-test:press! "C-SPC")
    (git-status-test:go-to! (substring (rev "main~1") 0 7))
    (git-branches-test:answer! "selected")
    (git-status-test:press! "b s")
    (git-status-test:press! "C-g")
    (git-branches-test:take-asked!)
    (check-equal? (list "selected" tip first) (list (git-branches-test:head "clean") (rev "selected") (rev "main")))))

(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status)
        (git-sequence) (transient-test) (git-status-test) (git-sequence-test) (git-test repositories))

(define repo (git-sequence-test:repository!))

(define git! git-sequence-test:git!)

(define start (git-sequence-test:hash "HEAD"))

(define (asked) (git-status-test:take-asked!))

(define (fresh!)
  (when (git:sequence-state repo) (git-sequence-test:fails! "cherry-pick" "--abort") (git-sequence-test:fails! "revert" "--abort"))
  (git-sequence-test:reset-to! repo start)
  (asked)
  (git-status-test:go-to! "Head:"))

(define (status-line? line) (and (member line (git-status-test:status)) #t))

(test "A shows the cherry-pick menu, starting with --ff; A A picks a commit asked for"
  (git-status-test:press! "A")
  (let ([m (transient-test:menu)])
    (check-equal? "Cherry-pick" (car m))
    (check (member '("- F" "Attempt fast-forward" "*--ff") (cdr (cadr m))))
    (check-equal? '(("Apply here" ("A" "Pick") ("a" "Apply") ("h" "Harvest") ("m" "Squash")) ("Apply elsewhere" ("d" "Donate") ("n" "Spinout") ("s" "Spinoff")))
                  (cddr m)))
  (git-status-test:press! "C-g")
  (git-status-test:answer! "clean")
  (git-status-test:press! "A")
  (git-status-test:press! "A")
  (check-equal? "Clean" (git-sequence-test:subject "HEAD")))

(test "a picking a commit that conflicts stops: Cherry Picking with the stopped commit joined; A offers Continue, Skip and Abort; continuing with unmerged files raises; A a asks and aborts"
  (fresh!)
  (git-status-test:answer! "other")
  (git-status-test:press! "A")
  (git-status-test:press! "A")
  (check (status-line? "Cherry Picking"))
  (check (status-line? (string-append "join " (git-sequence-test:short-hash "other") " Other")))
  (check (status-line? (string-append "onto " (git-sequence-test:short-hash "HEAD") " Polish x")))
  (asked)
  (git-status-test:press! "A")
  (check-equal? '("Cherry-pick" ("Actions" ("A" "Continue") ("s" "Skip") ("a" "Abort"))) (transient-test:menu))
  (check-equal? '("Cannot continue due to unresolved conflicts")
                (map condition-message (test-runner:reports-during (lambda () (git-status-test:press! "A")))))
  (git-status-test:answer! #t)
  (git-status-test:press! "A")
  (git-status-test:press! "a")
  (check-equal? '("Really abort cherry-pick? ") (asked))
  (check-equal? #f (git:sequence-state repo))
  (check-equal? start (git-sequence-test:hash "HEAD")))

(test "with no sequence, continue raises No cherry-pick or revert in progress"
  (fresh!)
  (git! "merge" "-q" "--no-ff" "--no-edit" "clean")
  (let ([merge (git-sequence-test:hash "HEAD")])
    (git-sequence-test:reset-to! repo start)
    (git-status-test:go-to! "Head:")
    (check-equal? '("No cherry-pick or revert in progress")
                  (map condition-message (test-runner:reports-during (lambda () (git-sequence-test:run! git-sequence:sequencer-continue)))))))

(test "V V reverts a commit, opening the message buffer for Revert \"SUBJECT\"; v reverts without committing, Reverting showing work"
  (fresh!)
  (git-status-test:answer! "HEAD")
  (git-status-test:press! "V")
  (git-status-test:press-done! "V")
  (git-status-test:wait-until-shown "COMMIT_EDITMSG")
  (git-status-test:press-done! "C-c C-c")
  (test-runner:wait-until (lambda () (string=? "Revert \"Polish x\"" (git-sequence-test:subject "HEAD"))))
  (fresh!)
  (git-status-test:answer! "HEAD~3")
  (git-status-test:press! "v")
  (check (status-line? "Reverting"))
  (check (status-line? (string-append "work " (git-sequence-test:short-hash "HEAD~3") " Mine g"))))

(test "A h moves a commit of another branch here and removes it there"
  (fresh!)
  (git-status-test:answer! "clean")
  (git-status-test:press! "A")
  (git-status-test:press! "h")
  (test-runner:wait-until (lambda () (string=? "Clean" (git-sequence-test:subject "HEAD"))))
  (test-runner:wait-until (lambda () (string=? "Base" (git-sequence-test:subject "clean"))))
  (check-equal? "main" (git:head-branch repo))
  (check-equal? "Clean" (git-sequence-test:subject "HEAD")))

(test "A d moves this branch's commit to another branch, removing it here"
  (fresh!)
  (git! "branch" "target" "main~1")
  (git-status-test:answer! "HEAD")
  (git-sequence-test:choose! "target")
  (git-status-test:press! "A")
  (git-status-test:press! "d")
  (test-runner:wait-until (lambda () (and (equal? "main" (git:head-branch repo)) (string=? "Edit x" (git-sequence-test:subject "main")))))
  (check-equal? "Polish x" (git-sequence-test:subject "target")))

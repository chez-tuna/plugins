(import (tuna) (test) (test-user) (test-runner) (buffers) (document) (views) (layout) (ui) (git) (git-mode) (git-status) (git-log)
        (git-status-test) (git-test repositories))

(define git! git-test/repositories:git!)

(git-test/repositories:rewriting! "repo")

(define repo (git:find-repository (git-status-test:path "repo")))

(define (hash r) (let ([s (git-status-test:git-out "repo" "rev-parse" r)]) (substring s 0 (- (string-length s) 1))))

(define (status!)
  (layout:switch-to-buffer (or (git-status-test:status-buffer) (begin (git-status:show repo) (git-status-test:status-buffer))))
  (git-status:show repo)
  (git-status-test:settle!)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(unpushed . "@{upstream}"))))

(define picked '())
(define quits 0)

(define (select!)
  (views:call-with-view (git-status-test:view)
    (lambda () (git-log:select repo "Type C-c C-c on a commit to pick it, or C-c C-k to abort"
                 (lambda (c) (set! picked (cons c picked))) (lambda () (set! quits (+ quits 1))))))
  (git-status-test:settle!))

(define (at) (let ([s (ui:section-at (git-status-test:view))]) (and s (ui:section-value s))))

(define (lines) (git-status-test:status))

(test "git-log:select shows a log of the current branch, selected, with the usage above the rows and in the echo area, point on the commit at point where it was called"
  (status!)
  (git-status-test:go-to! "Edit x")
  (git-status-test:take-said!)
  (select!)
  (check-equal? "*git-log-select: repo*" (git-status-test:shown-buffer))
  (check-equal? "Type C-c C-c on a commit to pick it, or C-c C-k to abort" (car (lines)))
  (check-equal? '("Type C-c C-c on a commit to pick it, or C-c C-k to abort") (git-status-test:take-said!))
  (check-equal? (hash "HEAD~") (at)))

(test "n and p move as in a log; C-c C-c kills the log, quitting its view, and calls the procedure with the commit"
  (git-status-test:press! "n")
  (check-equal? (hash "HEAD~2") (at))
  (git-status-test:press! "C-c C-c")
  (check-equal? (list (hash "HEAD~2")) picked)
  (check-equal? #f (buffers:find "*git-log-select: repo*"))
  (check-equal? "*git: repo*" (git-status-test:shown-buffer)))

(test "with no commit at point, point starts on the first commit that is no squash!, fixup! or amend! one; q and C-c C-k kill the log and call the quit procedure"
  (git-test/repositories:write-file! "repo/x.txt" "x1\nx2\nx3\nx4\n")
  (git! "repo" "commit" "-qam" "fixup! Polish x")
  (status!)
  (git-status-test:go-to! "Head:")
  (select!)
  (check-equal? (hash "HEAD~") (at))
  (git-status-test:press! "q")
  (check-equal? 1 quits)
  (check-equal? #f (buffers:find "*git-log-select: repo*"))
  (select!)
  (git-status-test:press! "C-c C-k")
  (check-equal? 2 quits)
  (git! "repo" "reset" "-q" "--hard" "HEAD~"))

(test "e and . pick as C-c C-c does"
  (status!)
  (git-status-test:go-to! "Mine g")
  (select!)
  (git-status-test:press! "e")
  (check-equal? (hash "HEAD~3") (car picked))
  (status!)
  (git-status-test:go-to! "Mine g")
  (select!)
  (git-status-test:press! ".")
  (check-equal? (hash "HEAD~3") (car picked)))

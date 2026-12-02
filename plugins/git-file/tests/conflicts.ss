(import (tuna) (options) (ask) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (git) (git-mode) (conflicts) (git-file) (git-status-test)
        (git-test repositories))

(define git! git-test/repositories:git!)

(git-test/repositories:rewriting! "repo")

(define (path name) (git-test/repositories:path (string-append "repo/" name)))

(define (merge!) (git-test/repositories:run! "repo" "sh" "-c" "git merge -q other >/dev/null 2>&1 || true"))

(define (on? b) (buffers:with-buffer b (conflicts:mode)))

(options:set! ask:message-writer (lambda (text) (void)))

(define (visit! name)
  (let ([b (files:visit (path name))])
    (layout:switch-to-buffer b)
    (test-runner:wait-until (lambda () (on? b)))
    b))

(test "a file git lists as unmerged is conflicted: visiting it turns conflicts:mode on; a tracked file with markers git does not list is not"
  (merge!)
  (let ([b (visit! "g.txt")])
    (check-equal? 2 (document:line (buffers:document b) (views:point (layout:selected-view)))))
  (git-test/repositories:write-file! "repo/x.txt" "<<<<<<< a\nx\n=======\ny\n>>>>>>> b\n")
  (let ([b (files:visit (path "x.txt"))])
    (layout:switch-to-buffer b)
    (test-user:settle)
    (check (not (on? b)))
    (buffers:kill! b)
    (git! "repo" "checkout" "--" "x.txt")))

(test "saving a conflicted file with no conflict left stages it, as Emacs's vc does"
  (let ([b (files:buffer-visiting (path "g.txt"))])
    (conflicts:keep! b (car (conflicts:conflicts b)) (car (conflicts:conflict-sides (car (conflicts:conflicts b)))))
    (files:save-buffer b)
    (test-runner:wait-until (lambda () (string=? "UU f.txt\n" (git-status-test:short "repo"))))))

(test "after the merge is aborted, a save with no marker stages nothing, as git no longer lists the file unmerged"
  (let ([b (visit! "f.txt")])
    (git! "repo" "merge" "--abort")
    (files:revert-from-file b)
    (test-runner:wait-until (lambda () (not (on? b))))
    (buffers:replace! b 1 1 "z")
    (files:save-buffer b)
    (test-user:settle)
    (check-equal? " M f.txt\n" (git-status-test:short "repo"))))

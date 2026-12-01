(import (tuna) (test) (test-user) (test-runner) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-stash)
        (transient-test) (git-status-test) (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(test "the stash list shows each stash's age alone; L there is the margin menu"
  (git-test/repositories:git! "repo" "stash" "-q")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:press! "z l")
  (let ([ms (test-user:elements (test-user:screen) "git-mode-margin")])
    (check-equal? 1 (length ms))
    (check-equal? '() (test-user:elements (car ms) "git-mode-margin-author"))
    (check-equal? 1 (length (test-user:elements (car ms) "git-mode-margin-date"))))
  (git-status-test:press! "L")
  (check-equal? '(("Margin" ("L" "Toggle visibility") ("l" "Cycle style") ("d" "Toggle details"))) (transient-test:menu))
  (git-status-test:press! "C-g"))

(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-log)
        (git-branches) (git-tags) (transient-test) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-branches-test:refs! "repo"))

(define (asked) (git-branches-test:take-asked!))

(define (margins) (test-user:elements (test-user:screen) "git-mode-margin"))

(define (authors) (map (lambda (m) (map test-user:element-text (test-user:elements m "git-mode-margin-author"))) (margins)))

(define (back-to-status!)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(test "on a branch label in a log's row, b b offers that branch, not the row's commit"
  (git-status-test:press! "l a")
  (git-status-test:go-to! "topic")
  (git-branches-test:answer! "")
  (git-status-test:press! "b b")
  (check-equal? '("Checkout (default topic): ") (asked)))

(test "on a tag label, t k offers that tag"
  (back-to-status!)
  (git-status-test:press! "l a")
  (git-status-test:go-to! "v1.1")
  (git-branches-test:answer! "" "n")
  (git-status-test:press! "t k")
  (check-equal? "Delete tag (default v1.1): " (car (asked))))

(test "the refs buffer's margin, hidden at first, shows each branch's committer and date; L is its margin menu with c Show commit counts"
  (back-to-status!)
  (git-status-test:press! "y")
  (check-equal? '() (margins))
  (git-status-test:press! "L")
  (check-equal? '(("Margin" ("L" "Toggle visibility") ("l" "Cycle style") ("d" "Toggle details") ("c" "Show commit counts"))) (transient-test:menu))
  (git-status-test:press! "L C-g")
  (check (member '("Tuna") (authors))))

(test "the refs margin shows tags only with git-branches:refs-margin-tags?"
  (define (tag-margins)
    (apply append (map (lambda (s) (test-user:elements s "git-mode-margin"))
                       (filter (lambda (s) (equal? "tag" (test-user:element-attribute s "data-type")))
                               (test-user:elements (test-user:screen) "ui-section")))))
  (check-equal? '() (tag-margins))
  (options:set! git-branches:refs-margin-tags? #t)
  (git-status-test:press! "g")
  (check (pair? (tag-margins)))
  (options:unset! git-branches:refs-margin-tags?))

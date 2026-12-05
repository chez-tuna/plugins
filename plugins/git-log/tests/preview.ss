(import (tuna) (test) (test-user) (test-runner) (timers) (options) (buffers) (views) (layout) (editing) (ui) (git) (git-mode) (git-diff)
        (git-status) (git-log) (git-log-test) (git-status-test))

(define repo (git-log-test:repository! "repo" 3))

(define status-view (git-status-test:view))

(define (h r) (git-log-test:hash "repo" r))

(define (view-of name) (find (lambda (v) (equal? name (buffers:name (views:buffer v)))) (layout:views)))

(define shown '())

;; git-diff:show-revision of three arguments calls itself with four, so
;; each showing is counted at its four-argument call.
(define (note next repository revision arguments . files)
  (when (pair? files) (set! shown (cons revision shown)))
  (apply next repository revision arguments files))

(define (log-with-commit-buffer! revision)
  (git-log-test:answer! revision)
  (git-status-test:press! "l o")
  (git-status-test:press! "RET")
  (layout:select! (view-of "*git-log: repo*"))
  (git-status-test:settle!))

(test "moving to another commit row by any command shows it in the commit buffer after git-log:preview-delay, without selecting it"
  (log-with-commit-buffer! "develop")
  (advice-add! git-diff:show-revision note)
  (git-status-test:press! "C-n")
  (test-runner:wait-until (lambda () (pair? shown)))
  (check-equal? (list (h "feature")) shown)
  (check-equal? "*git-log: repo*" (git-log-test:shown))
  (set! shown '())
  (git-status-test:press! "n")
  (test-runner:wait-until (lambda () (pair? shown)))
  (check-equal? (list (h "feature~1")) shown))

(test "motions within the delay show only the last row"
  (options:set! git-log:preview-delay 1)
  (set! shown '())
  (timers:hold-clock!)
  (git-status-test:press! "n")
  (timers:advance! 0.5)
  (git-status-test:press! "n")
  (timers:advance! 0.5)
  (git-status-test:press! "p")
  (timers:advance! 0.9)
  (check-equal? '() shown)
  (timers:advance! 0.1)
  (timers:release-clock!)
  (test-runner:wait-until (lambda () (pair? shown)))
  (test-user:settle)
  (check-equal? (list (h "feature~2")) shown)
  (options:unset! git-log:preview-delay))

(test "a click on a row's graph moves point to that row and previews it"
  (set! shown '())
  (let ([graphs (test-user:elements (test-user:screen) "commit-graph-row")])
    (test-user:click-element! (list-ref graphs 4)))
  (git-status-test:settle!)
  (check-equal? (h "develop~1") (ui:section-value (ui:section-at (git-status-test:view))))
  (test-runner:wait-until (lambda () (pair? shown)))
  (check-equal? (list (h "develop~1")) shown))

(test "without a commit buffer in view, moving shows nothing"
  (layout:select! (view-of "*git-revision: repo*"))
  (git-status-test:press! "q")
  (layout:select! (view-of "*git-log: repo*"))
  (set! shown '())
  (timers:hold-clock!)
  (git-status-test:press! "n")
  (timers:advance! (* 2 (git-log:preview-delay)))
  (test-user:settle)
  (timers:release-clock!)
  (check-equal? '() shown))

(test "the same holds in a reflog and a cherry buffer"
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:press! "l r")
  (git-status-test:press! "RET")
  (layout:select! (view-of "*git-reflog: repo*"))
  (set! shown '())
  (git-status-test:press! "n")
  (test-runner:wait-until (lambda () (pair? shown)))
  (check-equal? 1 (length shown))
  (layout:select! (view-of "*git-reflog: repo*"))
  (git-log-test:answer! "develop" "main")
  (git-status-test:press! "Y")
  (git-status-test:go-to! "Develop work")
  (set! shown '())
  (git-status-test:press! "p")
  (test-runner:wait-until (lambda () (pair? shown)))
  (check-equal? 1 (length shown))
  (advice-remove! git-diff:show-revision note))

(import (tuna) (test) (test-user) (test-runner) (hooks) (options) (modes) (buffers) (document) (views) (layout) (keys) (tables) (ui)
        (transient) (git) (git-mode) (git-status-test) (transient-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define repo (git-status-test:sample! "repo"))

(git-test/repositories:history! "repo" 200)

(tables:define-table keymap "Keys of the test's buffers.")

(hooks:define-hook rows-mode-hook "Called in each buffer of the mode.")

(modes:define-major-mode rows-mode (parent git-mode:mode) (lighter "Rows") (keymap keymap) (hook rows-mode-hook))

(hooks:define-hook plain-mode-hook "Called in each buffer of the mode.")

(tables:define-table plain-keymap "Keys of the test's buffers without a margin.")

(modes:define-major-mode plain-mode (parent git-mode:mode) (lighter "Plain") (keymap plain-keymap) (hook plain-mode-hook))

(buffers:define-kind line)

(define now (time-second (current-time 'time-utc)))

(define day 86400)

(define commits (git:commits repo "long" #f))

(define (rebuild! b)
  (buffers:with-buffer b
    (buffers:reconcile! b (document:token (buffers:document b) 0)
      (append
        (list (line '() "recent " (git-mode:margin (git:commit-name (car commits)) (- now (* 190 day)) "Someone With A Long Name") "\n")
              (line '() "old " (git-mode:margin (git:commit-name (cadr commits)) (- now (* 400 day)) "Ann") "\n")
              (line '() "one " (git-mode:margin (git:commit-name (caddr commits)) (- now day) "Ann") "\n"))
        (map (lambda (c) (line '() (git:commit-subject c) (git-mode:margin (git:commit-name c) (git:commit-author-time c) (git:commit-author c)) "\n"))
             commits)))))

(tables:set! git-mode:margins rows-mode (git-mode:margin-settings (git-mode:margin-parts shown author) (git-mode:margin-style age) 18))

(define b (git-mode:buffer repo "rows" rows-mode rebuild!))

(git-mode:refresh-buffer b)

(layout:switch-to-buffer b)

(test-user:settle)

(keys:bind! keymap "L" git-mode:show-margin-menu)

(keys:bind! keymap "x" git-mode:toggle-margin-shortstat)

;; Each drawn margin's parts, joined by spaces, in order.
(define (margins)
  (map (lambda (m)
         (let ([parts (apply append (map (lambda (class) (test-user:elements m class))
                                         '("git-mode-margin-author" "git-mode-margin-date" "git-mode-margin-insertions" "git-mode-margin-deletions" "git-mode-margin-files")))])
           (if (null? parts)
               (test-user:element-text m)
               (fold-left (lambda (acc p) (let ([t (test-user:element-text p)]) (if (string=? acc "") t (string-append acc " " t)))) "" parts))))
       (test-user:elements (test-user:screen) "git-mode-margin")))

(test "a row's margin is its author cut to the width with … and the age in the largest unit that fits once, singular for one"
  (check-equal? '("Someone With A Lo… 6 months" "Ann 1 year" "Ann 1 day") (list-head (margins) 3)))

(test "git-mode:margins gives a mode's margin; a mode with none draws none"
  (let ([plain (git-mode:buffer repo "plain" plain-mode rebuild!)])
    (git-mode:refresh-buffer plain)
    (layout:switch-to-buffer plain)
    (test-user:settle)
    (check-equal? '() (margins))
    (check-equal? '("This buffer has no margin")
                  (map condition-message (test-runner:reports-during (lambda () (commands:run git-mode:toggle-margin)))))
    (layout:switch-to-buffer b)))

(test "the margin menu holds L, l and d, which leave it open"
  (test-user:press! "L")
  (check-equal? '(("Margin" ("L" "Toggle visibility") ("l" "Cycle style") ("d" "Toggle details"))) (transient-test:menu))
  (test-user:press! "d")
  (check-equal? '("6 months" "1 year" "1 day") (list-head (margins) 3))
  (test-user:press! "d")
  (check (transient-test:menu)))

(test "L L hides and shows this buffer's margin"
  (test-user:press! "L")
  (check-equal? '() (margins))
  (test-user:press! "L")
  (check-equal? "Someone With A Lo… 6 months" (car (margins))))

(test "L l cycles the date: an abbreviated age, a date, the age again"
  (test-user:press! "l")
  (check-equal? '("Someone With A Lo… 6M" "Ann 1Y") (list-head (margins) 2))
  (test-user:press! "l")
  (let ([d (time-utc->date (make-time 'time-utc 0 (- now day)))])
    (check-equal? (format "Ann ~a-~2,'0d-~2,'0d ~2,'0d:~2,'0d" (date-year d) (date-month d) (date-day d) (date-hour d) (date-minute d))
                  (caddr (margins))))
  (test-user:press! "l")
  (check-equal? "Ann 1 day" (caddr (margins)))
  (test-user:press! "C-g"))

(test "with the shortstat, a drawn row shows … until its stat is read, then its insertions, deletions and files, nothing for a commit that changes nothing; one git run reads the drawn rows"
  (let* ([runs '()] [note (lambda (next repository names) (set! runs (cons names runs)) (next repository names))])
    (advice-add! git:shortstats note)
    (test-user:press! "x")
    (test-runner:wait-until (lambda () (and (pair? runs) (not (member "…" (list-tail (margins) 3))))))
    (advice-remove! git:shortstats note)
    (check-equal? 1 (length runs))
    (check-equal? (length (filter (lambda (n) (> (string-length n) 1)) (car runs))) (length (car runs)))
    (check (< (length (car runs)) (length commits)))
    (check-equal? "" (car (margins)))
    (test-user:press! "x")
    (check-equal? "Someone With A Lo… 6 months" (car (margins)))))

(test "git-mode:margin-settings refuses what is no set of parts, style or width"
  (check-raises assertion-violation? (git-mode:margin-settings '(shown) (git-mode:margin-style age) 18))
  (check-raises assertion-violation? (git-mode:margin-settings (git-mode:margin-parts shown) 'old 18))
  (check-raises assertion-violation? (git-mode:margin-settings (git-mode:margin-parts shown) (git-mode:margin-style age) 0)))

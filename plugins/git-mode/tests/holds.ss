(import (tuna) (test) (test-user) (test-runner) (timers) (commands) (git) (git-mode) (git-status) (git-status-test)
        (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(git-status-test:record-refreshes!)

(define nap '("-c" "alias.nap=!sleep 1" "nap"))

(define (events) (map (lambda (e) (if (eq? (car e) 'ended) (list 'ended (car (last-pair (cadr e)))) e)) (git-status-test:take-refreshes!)))

(define (running? last)
  (let ([c (git:running repo)]) (and c (equal? last (car (last-pair (git:command-arguments c)))))))

(define (refreshed?) (member '(after) (git-status-test:refreshes)))

;; A stopped command runs no after-command, so the test helper's own
;; settle, which counts commands, would wait for good.
(define (until-current!)
  (test-runner:wait-until (lambda () (and (not (git:queued? repo)) (refreshed?))))
  (git-mode:wait-until-current (git-status-test:status-buffer)))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (in-task thunk) (spawn-task (lambda (restore) (thunk))))

(commands:define-command (tag-then-nap)
  "Tags, then naps."
  (git-mode:run repo '("tag" "first"))
  (git-mode:run repo nap))

(commands:define-command (tag-then-pause)
  "Tags, then waits for good."
  (git-mode:run repo '("tag" "second"))
  (suspend (lambda (resume) (void))))

(commands:define-command (tag-then-refused)
  "Tags, then runs a step git refuses."
  (git-mode:call-with-failures-reported repo
    (lambda ()
      (git-mode:run repo '("tag" "third"))
      (git-mode:run repo '("checkout" "nowhere")))))

(commands:define-command (tag-beside-background)
  "Tags, starts a nap in the background and waits for its end."
  (git-mode:run repo '("tag" "fourth"))
  (git-mode:start repo nap (lambda (command) (void)))
  (test-runner:wait-until (lambda () (not (git:queued? repo))))
  (timers:sleep 0.3))

(commands:define-command (tag-wait-tag)
  "Tags, waits for the status buffer, and tags again."
  (git-mode:run repo '("tag" "fifth"))
  (git-mode:wait-until-current (git-status-test:status-buffer))
  (git-mode:run repo '("tag" "sixth")))

(test "a command stopped while its second step runs refreshes once, after that step ends"
  (git-status-test:take-refreshes!)
  (let ([t (in-task (lambda () (commands:run tag-then-nap)))])
    (test-runner:wait-until (lambda () (running? "nap")))
    (stop-task t))
  (until-current!)
  (check-equal? '((ended "first") (ended "nap") (before #f) (after)) (events)))

(test "a command stopped while paused after a step refreshes once, at the stop"
  (let ([t (in-task (lambda () (commands:run tag-then-pause)))])
    (test-runner:wait-until (lambda () (git:resolve-commit repo "second")))
    (timers:sleep 0.3)
    (check-equal? '((ended "second")) (events))
    (stop-task t))
  (until-current!)
  (check-equal? '((before #f) (after)) (events)))

(test "a command cancelled, as by C-g, while a step runs refreshes once, after the step"
  (git! "tag" "-d" "first")
  (let ([t (in-task (lambda () (commands:run tag-then-nap)))])
    (test-runner:wait-until (lambda () (running? "nap")))
    (cancel-task t))
  (until-current!)
  (check-equal? '((ended "first") (ended "nap") (before #f) (after)) (events)))

(test "a command whose step git refuses refreshes once, after it"
  (in-task (lambda () (commands:run tag-then-refused)))
  (until-current!)
  (check-equal? '((ended "third") (ended "nowhere") (before #f) (after)) (events)))

(test "a background command ending while a command holds the repository refreshes nothing until that command ends"
  (in-task (lambda () (commands:run tag-beside-background)))
  (until-current!)
  (check-equal? '((ended "fourth") (ended "nap") (before #f) (after)) (events)))

(test "a command that waits for its buffer between steps refreshes at the wait and after"
  (in-task (lambda () (commands:run tag-wait-tag)))
  (test-runner:wait-until (lambda () (git:resolve-commit repo "sixth")))
  (until-current!)
  (test-runner:wait-until (lambda () (= 2 (length (filter (lambda (e) (equal? e '(after))) (git-status-test:refreshes))))))
  (check-equal? '((ended "fifth") (before #f) (after) (ended "sixth") (before #f) (after)) (events)))

(import (tuna) (test-runner) (processes) (processes-test holding))

(define (flooding mode)
  (let ([p (processes-test/holding:start (processes-test/holding:make-recorder)
             '("sh" "-c" "read x; sleep 1; head -c 1000000 /dev/zero | tr '\\000' a; echo; echo done") mode)])
    (processes:send! p "go\n")
    (processes:id p)))

(processes-test/holding:keep! "flood-programs" (list (flooding 'wait) (flooding 'drop)))
(test-runner:wait-until
  (lambda () (for-all (lambda (p) (processes:pid p)) (processes:all))))

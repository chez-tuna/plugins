(import (tuna) (test-runner) (processes) (processes-test holding))

(define p (processes-test/holding:start (processes-test/holding:make-recorder)
            '("sh" "-c" "read x; sleep 1; head -c 18000000 /dev/zero; echo done") 'wait))
(processes:send! p "go\n")
(test-runner:wait-until (lambda () (processes:pid p)))
(processes-test/holding:keep! "big-program" (processes:id p))

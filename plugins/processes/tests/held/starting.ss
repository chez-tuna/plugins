(import (tuna) (test-runner) (processes) (processes-test holding))

(define p (processes-test/holding:start (processes-test/holding:make-recorder) '("sleep" "600") 'wait))
(test-runner:wait-until (lambda () (processes:pid p)))
(processes-test/holding:keep! "started-program" (list (processes:id p) (processes:pid p) (processes-test/holding:parent (processes:pid p))))

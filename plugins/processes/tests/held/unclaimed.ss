(import (tuna) (test-runner) (processes) (processes-test holding))

(define p (processes:start "sleep" '("600") (lambda (bytes end) (void)) (lambda (status) (void))
            (processes:options [held (processes:held-mode wait)])))
(test-runner:wait-until (lambda () (processes:pid p)))
(processes-test/holding:keep! "unclaimed-program" (list (processes:id p) (processes:pid p)))

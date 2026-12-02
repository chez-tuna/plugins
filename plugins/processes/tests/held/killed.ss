(import (tuna) (test-runner) (processes) (processes-test holding))

(define r (processes-test/holding:make-recorder))
(define p (processes-test/holding:start r '("sh" "-c" "echo one; read x; echo two $x; sleep 1; echo gap; read y; echo three $y") 'wait))
(processes-test/holding:wait-for r "one\n")
(processes:send! p "a\n")
(processes-test/holding:wait-for r "one\ntwo a\n")
(processes-test/holding:keep! "held-program" (list (processes:id p) (processes-test/holding:end r) (processes:pid p)))
(processes-test/holding:kill-self!)

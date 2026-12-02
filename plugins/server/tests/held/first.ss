(import (tuna) (test-runner) (processes) (server) (processes-test holding))

(test-runner:wait-until (lambda () (server:address)))
(define r (processes-test/holding:make-recorder))
(define p
  (processes-test/holding:start r
    (list "sh" "-c" (string-append "echo \"$TUNA_SOCKET\"; read x; '" (car (command-line)) "' --remote '(+ 40 2)'; sleep 600"))
    'wait))
(processes-test/holding:wait-until-output r)
(processes-test/holding:keep! "held"
  (list (processes:id p) (processes-test/holding:end r) (processes-test/holding:text r)))

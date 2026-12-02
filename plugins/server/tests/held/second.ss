(import (tuna) (test) (test-runner) (processes) (server) (processes-test holding))

(define kept (processes-test/holding:kept "held"))

(test "a held program's TUNA_SOCKET names the next Tuna of its data folder, which its tuna --remote reaches"
  (test-runner:wait-until (lambda () (server:address)))
  (check-equal? (string-append (server:address) "\n") (caddr kept))
  (let* ([r (processes-test/holding:make-recorder)]
         [p (processes-test/holding:reattach r (car kept) (cadr kept))])
    (processes:send! p "go\n")
    (processes-test/holding:wait-for r "42\n")
    (processes:stop! p)))

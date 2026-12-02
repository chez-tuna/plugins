(import (tuna) (test) (test-runner) (processes) (processes-test holding))

(define kept (processes-test/holding:kept "held-program"))

(test "the next Tuna lists the held program as its starter's and reattaches it from the offset kept: output written meanwhile arrives once, in order"
  (let ([held (processes-test/holding:held)])
    (check-equal? (list (car kept)) (map processes:held-id held))
    (check-equal? '("sh" "-c" "echo one; read x; echo two $x; sleep 1; echo gap; read y; echo three $y")
                  (processes:held-command-line (car held)))
    (check-equal? #f (processes:held-status (car held))))
  (let* ([r (processes-test/holding:make-recorder)]
         [p (processes-test/holding:reattach r (car kept) (cadr kept))])
    (check (processes:held? p))
    (check-equal? (car kept) (processes:id p))
    (check-equal? (caddr kept) (processes:pid p))
    (check-equal? (cadr kept) (processes:seen p))
    (processes-test/holding:wait-for r "gap\n")
    (processes:send! p "b\n")
    (check-equal? 0 (processes-test/holding:wait-for-exit r))
    (check-equal? "gap\nthree b\n" (processes-test/holding:text r))
    (check-equal? '() (processes-test/holding:held))))

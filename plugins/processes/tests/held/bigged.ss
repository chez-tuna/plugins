(import (tuna) (test) (test-runner) (processes) (processes-test holding))

(test "output kept past 16 MiB, under a log-size that allows it, is replayed whole once reattached"
  (let ([count 0] [end #f] [status #f])
    (processes:reattach (processes-test/holding:kept "big-program")
      (lambda (bytes at) (unless (eof-object? bytes) (set! count (+ count (bytevector-length bytes))) (set! end at)))
      (lambda (s) (set! status s)))
    (test-runner:wait-until (lambda () status))
    (check-equal? '(0 18000005 18000005) (list status count end))))

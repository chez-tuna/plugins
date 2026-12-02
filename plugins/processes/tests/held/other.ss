(import (tuna) (test) (test-runner) (processes) (processes-test holding))

(define kept (processes-test/holding:kept "attached-program"))

(test "a second Tuna of the data folder finds the program attached to the first, held elsewhere, and starts no duplicate"
  (check-equal? '() (processes-test/holding:held))
  (check-equal? #f (processes-test/holding:reattach (processes-test/holding:make-recorder) (car kept)))
  (check-equal? #t (processes:held-elsewhere? (car kept)))
  (check-equal? #f (processes:held-elsewhere? "0123456789abcdef"))
  (check (processes-test/holding:running? (cadr kept))))

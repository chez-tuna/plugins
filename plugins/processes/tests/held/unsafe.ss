(import (tuna) (test) (processes))

(test "a held start where a folder on the way to the sockets is not the user's alone runs the program unheld"
  (let ([p (processes:start "sleep" '("5") (lambda (bytes end) (void)) (lambda (status) (void))
             (processes:options [held (processes:held-mode wait)]))])
    (check-equal? #f (processes:held? p))
    (processes:stop! p)))

(import (tuna) (test) (test-runner))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (processes) (server))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "a program held across a restart reaches the next Tuna through the TUNA_SOCKET it was started with"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (test-runner:make-home! home "held/init.ss")
    (passes "held/first.ss" home)
    (passes "held/second.ss" home)))

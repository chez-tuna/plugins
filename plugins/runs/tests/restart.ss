(import (tuna) (test) (test-runner) (timers) (processes-test holding))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (runs))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (made-home name configuration)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home configuration)
    home))

(test "a run outlives a restart of Tuna"
  (let ([home (made-home "restarted" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (passes "restart/second.ss" home)))

(test "a run that ends while Tuna is away reports how it ended"
  (let ([home (made-home "ending" "restart/init.ss")])
    (passes "restart/ending.ss" home)
    (passes "restart/ended.ss" home)))

(test "a run never waits for Tuna, losing its oldest output instead"
  (let ([home (made-home "flood" "restart/flood-init.ss")])
    (passes "restart/flooding.ss" home)
    (timers:sleep 3)
    (passes "restart/flooded.ss" home)))

(test "a run whose holder is gone, as after a reboot, is reported at the next start and forgotten"
  (let ([home (made-home "gone" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (let* ([program (call-with-input-file (string-append home "/run-pid") read)]
           [holder (processes-test/holding:parent program)])
      (processes-test/holding:kill! holder 9)
      (check (processes-test/holding:ended-within? (list program holder) 3)))
    (let-values ([(status errors) (test-runner:run-file "restart/gone.ss" home)])
      (check-equal? 0 status)
      (check-equal? "! (runs) runs: the run in *run* ended while Tuna was away, and how it ended was not kept\n" errors))))

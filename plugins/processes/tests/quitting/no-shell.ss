(import (tuna) (timers) (processes))

(define started (processes:start "/usr/bin/true" '() (lambda (bytes end) (void))))

(let wait ([tries 3000])
  (unless (or (zero? tries) (processes:status started))
    (timers:sleep 0.01)
    (wait (- tries 1))))

(call-with-output-file (string-append (getenv "HOME") "/status")
  (lambda (p) (write (processes:status started) p)))
(exit)

(import (tuna) (test) (timers) (processes))

(define own-pid (number->string (get-process-id)))

;; ps gives the resident size in KiB.
(define (resident-mib)
  (let-values ([(status output errors) (processes:run "ps" (list "-o" "rss=" "-p" own-pid))])
    (quotient (read (open-string-input-port (utf8->string output))) 1024)))

(define (peak-for seconds)
  (let loop ([n (* seconds 4)] [peak 0])
    (cond
      [(= n 0) peak]
      [else (timers:sleep 0.25) (loop (- n 1) (max peak (resident-mib)))])))

(test "a process that floods output keeps Tuna's memory near the size of the log"
  (let ([flood (processes:start "cat" '("/dev/zero") (lambda (bytes end) (void)))])
    (check (< (peak-for 3) 400))
    (check (> (processes:output-end flood) 100000000))
    (processes:stop! flood)))

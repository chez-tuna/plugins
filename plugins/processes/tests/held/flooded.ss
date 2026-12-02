(import (tuna) (test) (test-runner) (timers) (processes) (processes-test holding))

(define ids (processes-test/holding:kept "flood-programs"))

(define (status-of id)
  (let ([found (find (lambda (h) (string=? (processes:held-id h) id)) (processes-test/holding:held))])
    (and found (processes:held-status found))))

(timers:sleep 3)

(test "past processes:log-size with no Tuna attached, a program in wait mode waits and loses nothing, and one in drop mode ends, having lost its oldest output; each reports its exit once reattached"
  (check-equal? '(#f 0) (map status-of ids))
  (let ([waited (processes-test/holding:make-recorder)] [dropped (processes-test/holding:make-recorder)])
    (processes-test/holding:reattach waited (car ids))
    (processes-test/holding:reattach dropped (cadr ids))
    (check-equal? 0 (processes-test/holding:wait-for-exit waited))
    (check-equal? 0 (processes-test/holding:wait-for-exit dropped))
    (check-equal? (string-append (make-string 1000000 #\a) "\ndone\n") (processes-test/holding:text waited))
    (check-equal? 0 (car (processes-test/holding:starts waited)))
    (check (> (car (processes-test/holding:starts dropped)) 0))
    (check (< (string-length (processes-test/holding:text dropped)) 1000000))
    (check-equal? 1000006 (processes-test/holding:end dropped))
    (let ([text (processes-test/holding:text dropped)])
      (check-equal? "a\ndone\n" (substring text (- (string-length text) 7) (string-length text))))))

(import (tuna) (test) (test-runner) (undo) (undo-log disk) (buffers) (document) (files) (undo-log-test session) (undo-log-test logs))

(define path (undo-log-test/session:home-path "t.txt"))
(test-runner:wait-until (lambda () (files:buffer-visiting path)))
(define t (files:buffer-visiting path))

(test "a log a crash cut short gives the next start what its whole records hold, and is written again whole"
  (check-equal? (call-with-input-file (undo-log-test/session:home-path "before") read)
    (list (document:text (buffers:document t)) (map (lambda (s) (list (car s) (cadr s))) (cddr (undo:history t)))))
  (check-equal? #f (buffers:modified? t))
  (let ([file (undo-log-test/logs:log-of path)])
    (test-runner:wait-until (lambda () (let-values ([(records torn?) (read-log file)]) (not torn?))))))

(exit)

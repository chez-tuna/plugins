(import (tuna) (test) (test-runner) (undo) (buffers) (document) (files) (undo-log-test session))

(define path (undo-log-test/session:home-path "grown.txt"))
(test-runner:wait-until (lambda () (files:buffer-visiting path)))
(define g (files:buffer-visiting path))

(test "a log written again whole, without the moves that no longer count, gives the next start the same text and history"
  (check-equal? (call-with-input-file (undo-log-test/session:home-path "before") read)
    (list (document:text (buffers:document g)) (map (lambda (s) (list (car s) (cadr s))) (cddr (undo:history g))))))

(exit)

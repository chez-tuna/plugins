(import (tuna) (test-user) (test-runner) (undo) (buffers) (commands) (document) (files) (undo-log-test session) (undo-log-test logs))

(define path (undo-log-test/session:home-path "grown.txt"))
(undo-log-test/logs:write-text! path "grown\n")
(define g (files:visit path))

(define (count-at) (length (filter (lambda (k) (eq? k 'at)) (undo-log-test/logs:kinds path))))

(buffers:replace! g 1 1 "x")
(undo-log-test/logs:logged-kinds path 4)
(do ([i 0 (+ i 1)]) ((= i 100))
  (buffers:replace! g 1 1 (make-string 1000 #\g))
  (test-user:settle)
  (buffers:with-buffer g (commands:run undo:undo 1))
  (test-user:settle)
  (buffers:with-buffer g (commands:run undo:redo 1))
  (test-user:settle))
(test-runner:wait-until (lambda () (< 0 (count-at) 100)))

(call-with-output-file (undo-log-test/session:home-path "before")
  (lambda (p)
    (write (list (document:text (buffers:document g)) (map (lambda (s) (list (car s) (cadr s))) (cddr (undo:history g)))) p)))
(exit)

(import (tuna) (test) (test-runner) (buffers) (document) (files) (undo-log-test session))

(define path (undo-log-test/session:home-path "e.txt"))
(test-runner:wait-until (lambda () (files:buffer-visiting path)))
(define e (files:buffer-visiting path))

(test "once the log can be read again, the next start has its unsaved edits back"
  (check-equal? '("1 gamma\n" #t) (list (document:text (buffers:document e)) (buffers:modified? e))))

(exit)

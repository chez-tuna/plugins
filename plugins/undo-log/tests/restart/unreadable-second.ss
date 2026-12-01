(import (tuna) (test) (test-runner) (test-user) (undo) (buffers) (document) (files) (undo-log-test session))

(define reports '())
(advice-add! report (lambda (next c) (set! reports (cons c reports))))

(define path (undo-log-test/session:home-path "e.txt"))
(test-runner:wait-until (lambda () (files:buffer-visiting path)))
(define e (files:buffer-visiting path))

(test "a log that cannot be read is reported and left as it is, and the buffer starts a history of its own, which no save logs"
  (check-equal? '(#t) (map i/o-file-protection-error? reports))
  (check-equal? '("gamma\n" #f (0 0)) (list (document:text (buffers:document e)) (buffers:modified? e) (list-head (undo:history e) 2)))
  (buffers:replace! e 1 1 "x ")
  (test-user:settle)
  (files:save-buffer e)
  (buffers:replace! e 1 1 "y ")
  (test-user:settle))

(exit)

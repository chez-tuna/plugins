(import (tuna) (test) (test-runner) (undo) (buffers) (commands) (document) (files) (undo-log-test session))

(define path (undo-log-test/session:home-path "c.txt"))
(test-runner:wait-until (lambda () (files:buffer-visiting path)))
(define c (files:buffer-visiting path))

(define (text-and-modified) (list (document:text (buffers:document c)) (buffers:modified? c)))

(define (run command) (buffers:with-buffer c (commands:run command 1)))

(test "a restart visits the file with the edit made after its save, and undo and redo cross the saved state"
  (check-equal? '("3 1 alpha\n" #t) (text-and-modified))
  (run undo:undo)
  (check-equal? '("1 alpha\n" #f) (text-and-modified))
  (run undo:undo)
  (check-equal? '("alpha\n" #t) (text-and-modified))
  (run undo:redo)
  (run undo:redo)
  (check-equal? '("3 1 alpha\n" #t) (text-and-modified)))

(exit)

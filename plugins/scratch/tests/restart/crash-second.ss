(import (tuna) (test) (test-runner) (commands) (buffers) (document) (undo) (scratch))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))
(define a (buffers:find "*scratch*"))
(define (text) (document:text (buffers:document a)))
(define (undo!) (buffers:with-buffer a (commands:run undo:undo 1)))

(test "after a crash a scratch buffer has the text and history of the last batch written, though its text file holds an earlier one"
  (check-equal? '("first second third" #t) (list (text) (buffers:modified? a)))
  (undo!)
  (check-equal? "first second" (text))
  (undo!)
  (check-equal? "first" (text))
  (undo!)
  (check-equal? '("" #f) (list (text) (buffers:modified? a))))

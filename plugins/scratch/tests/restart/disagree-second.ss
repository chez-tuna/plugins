(import (tuna) (test) (test-runner) (commands) (buffers) (document) (undo) (scratch))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))
(define a (buffers:find "*scratch*"))

(test "a text file that names a state its log does not hold gives the buffer its text alone, a new history and a warning"
  (check-equal? '("kept text" #t) (list (document:text (buffers:document a)) (buffers:modified? a)))
  (check-equal? 1 (length (cddr (undo:history a))))
  (check-equal? '("the undo history of ~a could not be read back, so it keeps its text and starts a new history")
                (map condition-message (filter warning? (getprop 'scratch-test 'reports '())))))

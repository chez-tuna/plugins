(import (tuna) (test) (test-runner) (options) (ask) (commands) (buffers) (document) (undo) (buffer-picker) (scratch))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))
(define a (buffers:find "*scratch*"))

(test "the restored history, not the saved flag, says the buffer is modified, so C-x k asks"
  (check-equal? '("first second third" #t) (list (document:text (buffers:document a)) (buffers:modified? a)))
  (let ([asked '()])
    (options:with ([ask:multiple-choice-reader (lambda (question options) (set! asked (cons question asked)) 'no)])
      (commands:run buffer-picker:kill-buffer a))
    (check-equal? '("Buffer *scratch* has unsaved text; kill anyway? ") asked)))

(import (tuna) (test) (test-runner) (buffers) (document) (scratch))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))

(test "a start that exited before the restore ran still had the kept scratch buffer to give back"
  (check-equal? "kept text" (document:text (buffers:document (buffers:find "*scratch*")))))

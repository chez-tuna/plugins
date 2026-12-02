(import (tuna) (test-runner) (buffers) (scratch) (scratch-test kept))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))
(define a (buffers:find "*scratch*"))
(buffers:replace! a 1 1 "kept")
(scratch-test/kept:settle)
(buffers:replace! a 5 5 " text")
(scratch-test/kept:settle)

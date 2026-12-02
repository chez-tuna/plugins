(import (tuna) (test-runner) (buffers) (scratch) (scratch-test kept))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))
(define b (scratch:make "*kept*"))
(buffers:replace! b 1 1 "kept text")
(scratch-test/kept:settle)
(scratch-test/kept:id-of "*kept*")
(test-runner:wait-until (lambda () (= 2 (length (scratch-test/kept:files-of (scratch-test/kept:id-of "*kept*"))))))

(import (tuna) (test) (test-runner) (buffers) (document) (scratch) (scratch-test kept))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))

(test "while scratch:keep? is false no scratch buffer is restored, and an edit writes nothing"
  (check-equal? '(#f "") (list (buffers:find "*kept*") (document:text (buffers:document (buffers:find "*scratch*")))))
  (let ([before (scratch-test/kept:kept-files)] [b (scratch:make "*not kept*")])
    (buffers:replace! b 1 1 "lost at exit")
    (scratch-test/kept:settle)
    (scratch-test/kept:settle)
    (check-equal? before (scratch-test/kept:kept-files))))

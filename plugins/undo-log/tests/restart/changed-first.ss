(import (tuna) (test-user) (buffers) (files) (undo-log-test session) (undo-log-test logs))

(define path (undo-log-test/session:home-path "d.txt"))
(undo-log-test/logs:write-text! path "delta\n")
(define d (files:visit path))
(buffers:replace! d 1 1 "x ")
(test-user:settle)
(exit)

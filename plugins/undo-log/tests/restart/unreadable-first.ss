(import (tuna) (test-user) (buffers) (files) (undo-log-test session) (undo-log-test logs))

(define path (undo-log-test/session:home-path "e.txt"))
(undo-log-test/logs:write-text! path "gamma\n")
(define e (files:visit path))
(buffers:replace! e 1 1 "1 ")
(undo-log-test/logs:logged-kinds path 4)
(exit)

(import (tuna) (test-runner) (timers) (pi))

(test-runner:wait-until (lambda () (and (pair? (pi:chats)) (pi:chat-process (car (pi:chats))))))
(call-with-output-file "attached" (lambda (p) (write #t p)))
(timers:sleep 100)

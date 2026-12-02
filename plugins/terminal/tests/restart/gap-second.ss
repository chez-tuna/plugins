(import (tuna) (test) (test-runner) (buffers) (terminal) (terminal-test))

(test "a terminal whose saved offset its holder no longer keeps starts again from the oldest output kept, saying that earlier output was not kept"
  (test-runner:wait-until (lambda () (buffers:find "*terminal*")))
  (let ([t (buffers:find "*terminal*")])
    (test-runner:wait-until (lambda () (terminal-test:index-of (terminal-test:text t) "[Earlier output was not kept.]")))
    (check (not (terminal-test:index-of (terminal-test:text t) "\n1\n2\n3\n")))
    (terminal:send! t "echo after\r")
    (terminal-test:wait-for t "\nafter\n$ ")))

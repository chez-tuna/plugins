(import (tuna) (test-runner) (buffers) (processes) (runs) (runs-test))

(define b (runs:start "*run*" "echo one; sleep 3; echo two" runs-test:home))
(test-runner:wait-until (lambda () (runs-test:index-of (runs-test:text b) "one\n")))
(call-with-output-file "run-pid" (lambda (p) (write (processes:pid (car (processes:all))) p)))

(import (tuna) (test-runner) (buffers) (processes) (runs) (runs-test))

(define b (runs:start "*flood*" "echo one; sleep 1; seq 1 20000" runs-test:home))
(test-runner:wait-until (lambda () (runs-test:index-of (runs-test:text b) "one\n")))

(import (tuna) (test-runner) (buffers) (runs) (runs-test))

(define b (runs:start "*ending*" "echo one; sleep 1; echo two; exit 3" runs-test:home))
(test-runner:wait-until (lambda () (runs-test:index-of (runs-test:text b) "one\n")))

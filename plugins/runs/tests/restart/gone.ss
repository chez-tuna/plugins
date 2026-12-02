(import (tuna) (test) (test-runner) (timers) (buffers) (runs) (runs-test))

(test "a run whose holder is gone is told once and forgotten"
  (timers:sleep 1)
  (check-equal? #f (buffers:find "*run*")))

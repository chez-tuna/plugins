(import (tuna) (test) (test-runner) (timers) (buffers) (runs) (runs-test))

(timers:sleep 2)

(test "a run that ended while no Tuna was attached shows its output and its end once reattached"
  (test-runner:wait-until (lambda () (buffers:find "*ending*")))
  (let ([b (buffers:find "*ending*")])
    (check-equal? 3 (runs-test:ended b))
    (check-equal? '("Run started at TIME in ~/" "" "echo one; sleep 1; echo two; exit 3" "one" "two" "" "Run exited with code 3 at TIME")
                  (runs-test:lines b))))

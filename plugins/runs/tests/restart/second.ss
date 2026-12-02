(import (tuna) (test) (test-runner) (buffers) (processes) (runs) (runs-test))

(test "after a restart the run's buffer is made again with its header and output, and the same program goes on"
  (test-runner:wait-until (lambda () (buffers:find "*run*")))
  (let ([b (buffers:find "*run*")])
    (test-runner:wait-until (lambda () (pair? (processes:all))))
    (check (runs:run-buffer? b))
    (check-equal? #f (runs:status b))
    (check-equal? "echo one; sleep 3; echo two" (runs:command b))
    (check-equal? (call-with-input-file "run-pid" read) (processes:pid (car (processes:all))))
    (check-equal? 0 (runs-test:ended b))
    (check-equal? '("Run started at TIME in ~/" "" "echo one; sleep 3; echo two" "one" "two" "" "Run finished at TIME, after S s")
                  (runs-test:lines b))))

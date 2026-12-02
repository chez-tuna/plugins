(import (tuna) (test) (test-runner) (buffers) (scratch) (scratch-test kept))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))

(test "a start after one with scratch:keep? false restores none"
  (check-equal? '("*scratch*") (map buffers:name (filter scratch:scratch? (buffers:all)))))

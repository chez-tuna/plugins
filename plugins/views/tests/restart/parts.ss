(import (tuna) (test) (test-runner) (views) (buffers) (views-test session))

(test-runner:wait-for-batch)

(test "the layout's view, found by layout while the configuration loaded, came back with its point"
  (let ([v (views:find (call-with-input-file (views-test/session:home-file "notes-view") read))])
    (check-equal? '("notes" 5) (list (buffers:name (views:buffer v)) (views:point v)))))

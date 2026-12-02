(import (tuna) (test) (test-runner) (layout) (views) (buffers) (views-test session))

(define v (layout:selected-view))

(test "the layout starts on a view of notes"
  (check-equal? "notes" (buffers:name (views:buffer v))))

(views:set-point! v 5)
(call-with-output-file (views-test/session:home-file "notes-view") (lambda (p) (write (views:id v) p)) 'replace)
(test-runner:wait-for-batch)

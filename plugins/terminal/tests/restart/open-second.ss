(import (tuna) (test) (test-runner) (commands) (buffers) (views) (layout) (terminal))

(test "after a restart plain terminal:open returns to the shell used last, and C-u 1 to *terminal*"
  (test-runner:wait-until (lambda () (and (buffers:find "*terminal*") (buffers:find "*terminal*<2>") (buffers:find "*sleep*"))))
  (commands:run terminal:open)
  (check-equal? "*terminal*<2>" (buffers:name (views:buffer (layout:selected-view))))
  (parameterize ([commands:prefix-argument 1]) (commands:run terminal:open))
  (check-equal? "*terminal*" (buffers:name (views:buffer (layout:selected-view)))))

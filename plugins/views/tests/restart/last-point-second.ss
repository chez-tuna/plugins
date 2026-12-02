(import (tuna) (test) (views) (buffers))

(test "the restored view that no plugin claimed went without leaving its buffer a last point, so the saved one stands"
  (check-equal? '(#f 5) (list (views:find 300) (views:last-point (buffers:find "notes")))))

(import (buffers))

(buffers:make " *internal*" "x\n")

(import (test) (layout) (views))

(test "the layout never starts on an internal buffer: its view waits for *scratch*"
  (check-equal? #f (views:buffer (layout:selected-view)))
  (check-equal? '(" *internal*" " *layout*" " *popups*") (map buffers:name (buffers:all))))

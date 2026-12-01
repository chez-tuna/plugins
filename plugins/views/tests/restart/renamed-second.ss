(import (tuna) (test) (views) (buffers) (views-test session) (views-test fill))

(define todo (buffers:make "todo" "one\n"))
(views-test/session:make-host!)

(test "a saved view waits for the name its buffer had last, and positions past the end of a shorter buffer are clamped"
  (let ([v (views:find 300)])
    (check-equal? todo (views:buffer v))
    (check-equal? '(5 (5 5) (1 6)) (list (views:point v) (map views:cursor-point (views:cursors v))
                                         (call-with-values (lambda () (views:bounds v)) list)))))

(test "the plugin's own options set in the view come back, and another plugin's do not"
  (check-equal? '(1 #f 70)
    (views:with-view (views:find 300) (list (views:drawn-screens) (views:cursor-visible) (views-test/fill:column)))))

(import (tuna) (test) (test-user) (layout) (layout-scroll) (layout-float) (views) (layout-float-test session))

(layout-float-test/session:make-buffers!)

(test "the layout comes back as it was, with the view selected last in it; the popup does not"
  (check-equal? (call-with-input-file (layout-float-test/session:expected-file) read) (layout-float-test/session:tree))
  (check-equal? '(layout:popups-root ()) (layout-float-test/session:popups))
  (check-equal? 303 (views:id (layout:selected-view)))
  (check-equal? '(301 302 303) (map views:id (layout:views))))

(test "the strip, whose scroll is not saved, is placed at its focused column, the one holding the selected view"
  (test-user:settle)
  (let ([s (car (test-user:elements-with (test-user:screen (test-user:client)) "data-scroller"))])
    (check-equal? '("303" "nearest" "303")
                  (map (lambda (name) (test-user:element-attribute s name)) '("data-place-item" "data-place-align" "data-place-focus")))))

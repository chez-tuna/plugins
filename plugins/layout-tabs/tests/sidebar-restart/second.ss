(import (test) (layout) (layout-split) (layout-tabs) (views) (buffers) (document)
        (layout-tabs-test panels))

(define expected (call-with-input-file (string-append (getenv "HOME") "/expected.ss") read))

(test "after a restart the sidebars are as they were, and the panels' buffers, made again, fill their tabs"
  (check-equal? (car expected) (car (document:datums (buffers:document layout:buffer))))
  (check-equal? (cadr expected) (views:id (layout:selected-view)))
  (check-equal? (caddr expected) (map views:id (layout:views)))
  (check (eq? layout-tabs-test/panels:counter (views:buffer (layout:find-view layout-tabs-test/panels:counter))))
  (check-equal? '(#f #t)
                (map (lambda (side) (document:node-attribute (layout-tabs:side-tabs side) 'collapsed #f))
                     (list (layout:direction left) (layout:direction down))))
  (check-equal? '(" *Counter*" " *Tabs panel*")
                (map (lambda (c) (buffers:name (views:buffer (layout:part-view c))))
                     (layout-tabs:tabs (layout-tabs:side-tabs (layout:direction left))))))

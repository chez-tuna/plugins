(import (test) (test-user) (layout) (layout-split) (layout-tabs) (views) (buffers) (document) (timers)
        (layout-tabs-test panels))

(define left (layout:direction left))

(define (named name) (or (buffers:find name) (buffers:make name (string-append name "\n"))))

(define scratch (layout:selected-view))

(define placement layout-tabs-test/panels:placement)

(test "a sidebar is made, a tab closed, tabs reordered and shown, the sidebar widened, and a bottom sidebar collapsed"
  (layout:display-buffer layout-tabs-test/panels:tabs-panel placement)
  (layout:display-buffer layout-tabs-test/panels:counter placement)
  (layout:select! (layout:display-buffer (named "*closed*") placement))
  (test-user:press! "C-x t 0")
  (layout:select! (layout:find-view layout-tabs-test/panels:counter))
  (test-user:press! "C-x w w J RET")
  (test-user:press! "C-x }")
  (check-equal? '(columns 31) (document:node-attribute (layout:region-of (layout:selected-view)) 'size #f))
  (layout:select! scratch)
  (layout:display-buffer (named "*bottom*")
    (layout-tabs:display-in-side-tabs (layout:direction down) 40 '(lines 15) '((unsplittable . #t) (dedicated . #t))
      `((strip . ,(layout-tabs:strip up)) (collapsible . #t) (collapsed . #t))))
  (check-equal? '(" *Counter*" " *Tabs panel*")
                (map (lambda (c) (buffers:name (views:buffer (layout:part-view c)))) (layout-tabs:tabs (layout-tabs:side-tabs left))))
  (timers:sleep 0)
  (call-with-output-file (string-append (getenv "HOME") "/expected.ss")
    (lambda (p)
      (write (list (car (document:datums (buffers:document layout:buffer))) (views:id (layout:selected-view)) (map views:id (layout:views)))
             p))))

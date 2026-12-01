(import (tuna) (test) (buffers) (views) (layout) (layout-split) (tables) (files) (git-status) (git-status-test))

(define repo (git-status-test:sample! "repo"))

(define a-py (files:visit (git-status-test:path "repo/a.py")))

(layout:switch-to-buffer a-py)

(define file-view (git-status-test:view))

(define notes-view (layout-split:split-view! file-view (layout-split:direction row) (buffers:make "notes" "")))

(tables:set! layout:display-rules git-status:buffer? layout:display-zoomed)

(test "with the page's rule, C-x g shows the status zoomed in the selected view, and q there shows the file and both views again"
  (layout:select! file-view)
  (git-status-test:press! "C-x g")
  (check-equal? '("*git: repo*" #t #t)
                (list (git-status-test:shown-buffer) (eq? file-view (git-status-test:view)) (eq? file-view (layout:zoomed-view))))
  (git-status-test:press! "q")
  (check-equal? '("a.py" #f 2)
                (list (buffers:name (views:buffer file-view)) (layout:zoomed-view) (length (layout:views)))))

(test "with the rule, C-x g where the status is shown beside selects that view and zooms it"
  (views:set-buffer! notes-view (git-status-test:status-buffer))
  (layout:select! file-view)
  (git-status-test:press! "C-x g")
  (check-equal? '(#t #t) (list (eq? notes-view (git-status-test:view)) (eq? notes-view (layout:zoomed-view))))
  (git-status-test:press! "q")
  (check-equal? '(#f 2) (list (layout:zoomed-view) (length (layout:views)))))

(test "with no rule, C-x g where the status is shown selects that view and zooms nothing"
  (tables:remove! layout:display-rules git-status:buffer?)
  (views:set-buffer! notes-view (git-status-test:status-buffer))
  (layout:select! file-view)
  (git-status-test:press! "C-x g")
  (check-equal? '(#t #f 2) (list (eq? notes-view (git-status-test:view)) (layout:zoomed-view) (length (layout:views)))))

(import (tuna) (test) (views) (buffers) (document) (keys) (commands) (layout) (web) (haml) (test-user)
        (views-test page))

(define (draw-cell node view) (haml (:div.views-test-cell "cell")))

(buffers:define-kind cell (content atom) (draw draw-cell))

(define (draw-grid node view) (haml (:div.views-test-grid (views:draw-children view node))))

(buffers:define-kind grid (content nodes) (whole) (draw draw-grid))

(define (grid-buffer cells)
  (buffers:make (buffers:free-name "grid") (apply grid '() (map (lambda (i) (cell '())) (iota cells)))))

(define page (views-test/page:open 300))

(test "a view of a buffer whose root is whole draws every child and no spacer, however many rows its page wants"
  (let* ([v (views:make (grid-buffer 300))] [e (views-test/page:view-element page v)])
    (check-equal? 300 (length (test-user:elements e "views-test-cell")))
    (check-equal? #f (views-test/page:spacer e "below"))
    (check-equal? #f (views-test/page:spacer e "above"))
    (check-equal? "" (test-user:element-attribute (car (test-user:elements e "view-lines")) "data-whole"))))

(test "a root that is not whole still draws a run of its lines, with a spacer for the rest"
  (let* ([v (views:make (buffers:make (buffers:free-name "lines")
                                      (apply string-append (map (lambda (i) "line\n") (iota 3000)))))]
         [e (views-test/page:view-element page v)])
    (check (views-test/page:spacer e "below"))
    (check-equal? #f (test-user:element-attribute (car (test-user:elements e "view-lines")) "data-whole"))))

(define target-view (layout:selected-view))

(commands:define-command (move-to-end)
  "Moves point in the test's view to its buffer's end."
  (views:set-point! target-view (- (document:length (buffers:document (views:buffer target-view))) 1)))

(keys:bind! keys:global "C-c e" move-to-end)

(test "views:leading-client is #f for a view no client has drawn, then the client whose input last acted on the view"
  (check-equal? #f (views:leading-client (views:make (grid-buffer 3))))
  (views:set-buffer! target-view (buffers:make (buffers:free-name "text") "one\ntwo\n"))
  (let ([first (views-test/page:open 300)] [second (views-test/page:open 200)])
    (test-user:press! (views-test/page:client second) "C-c e")
    (check (eq? (views-test/page:client second) (views:leading-client target-view)))
    (test-user:press! (views-test/page:client first) "C-c e")
    (check (eq? (views-test/page:client first) (views:leading-client target-view)))
    (web:close-client! (views-test/page:client first))
    (web:close-client! (views-test/page:client second))))

(test "views:leading-client raises for what is not a view"
  (check-raises assertion-violation? (views:leading-client 'view)))

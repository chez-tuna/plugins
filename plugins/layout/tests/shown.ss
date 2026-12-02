(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (views) (buffers) (document) (commands) (keys) (haml)
        (layout-test parts) (layout-test focus))

(define atom layout-test/parts:atom)
(define view-named layout-test/focus:view-named)
(define selected layout-test/focus:selected)
(define shown layout-test/focus:shown)
(define who layout-test/focus:who)

(define (closed? node) (and (document:node-attribute node 'closed #f) #t))

(define (draw-drawer node children focused draw-child client)
  (haml (:div.drawer (map draw-child (if (closed? node) (list) children)))))

(define (drawer-shown node children focused) (if (closed? node) '() children))

(define (open-drawer! node child) (layout:set-part-attribute! node 'closed #f))

(layout:define-container drawer (draw draw-drawer) (shown drawer-shown) (reveal open-drawer!))

(layout:define-container shut-drawer (draw draw-drawer) (shown drawer-shown))

(define (leave-shut node child) (void))

(layout:define-container stuck-drawer (draw draw-drawer) (shown drawer-shown) (reveal leave-shut))

(define stray? #f)

(define (stray-shown node children focused) (if stray? (list 'nothing) children))

(layout:define-container stray (draw draw-drawer) (shown stray-shown))

(define (serious-warning-shown node children focused)
  (raise (condition (make-warning) (make-error) (make-message-condition "both"))))

(layout:define-container serious-warning (draw draw-drawer) (shown serious-warning-shown))

(define (first-shown node children focused) (list (or focused (car children))))

(layout:define-container one-at-a-time (draw draw-drawer) (shown first-shown))

(define (row . parts) (apply layout-split:container '((direction . row)) parts))

(define (part-of v) (document:enclosing (buffers:document layout:buffer) (document:node-start (layout:view-node v))))

(define (close! v) (layout:set-part-attribute! (part-of v) 'closed #t))

(define (opened? v) (not (closed? (part-of v))))

(define %chosen #f)

(commands:define-command (select-chosen)
  "Selects the view a test chose."
  (layout:select! %chosen))

(keys:bind! keys:global "C-c s" select-chosen)

(define (drawer-beside! kind)
  (let ([a (view-named "a")] [b (view-named "b")] [c (view-named "c")])
    (layout-test/focus:reset! (row (atom a) (kind '() (atom b) (atom c))))
    (layout:select! a)
    (values a b c)))

(test "a kind's shown clause decides which children's views layout:views counts; draw still gets every child"
  (let-values ([(a b c) (drawer-beside! drawer)])
    (check-equal? '("a" "b" "c") (remove "echo" (shown)))
    (close! b)
    (check-equal? '("a") (remove "echo" (shown)))
    (test-user:settle)
    (check-equal? 1 (length (test-user:elements (test-user:screen) "drawer")))))

(test "closing the container that holds the selected view selects its successor, which is the reference view from then on"
  (let-values ([(a b c) (drawer-beside! drawer)])
    (layout:select! b)
    (close! b)
    (check-equal? "a" (selected))
    (check-equal? '("a" "b") (list-head (layout-test/focus:order) 2))))

(test "a view a container hides is no reference view: while a prompt is selected the hiding moves it on and the selection stays"
  (let-values ([(a b c) (drawer-beside! drawer)])
    (layout:select! b)
    (layout-test/focus:ask!)
    (check-equal? "b" (who (layout:other-view-for-scrolling)))
    (close! b)
    (check-equal? '(" *Minibuf*" "a") (list (selected) (who (layout:other-view-for-scrolling))))
    (layout-test/focus:end-prompt!)))

(test "selecting a view a container hides asks the kind's reveal clause to show it, so the selected view is shown"
  (let-values ([(a b c) (drawer-beside! drawer)])
    (close! b)
    (layout:select! c)
    (check-equal? "c" (selected))
    (check (opened? c))
    (check-equal? '("a" "b" "c") (remove "echo" (shown)))))

(test "a Super move, the part mode and a command that selects reveal the hidden view they choose"
  (let-values ([(a b c) (drawer-beside! drawer)])
    (layout:select! b)
    (layout:select! a)
    (close! b)
    (test-user:press! "s-<right>")
    (check-equal? "b" (selected))
    (check (opened? b)))
  (let-values ([(a b c) (drawer-beside! drawer)])
    (close! b)
    (test-user:press! "C-x w w l")
    (check-equal? "b" (selected))
    (check (opened? b))
    (test-user:press! "RET"))
  (let-values ([(a b c) (drawer-beside! drawer)])
    (close! b)
    (set! %chosen c)
    (test-user:press! "C-c s")
    (check-equal? "c" (selected))
    (check (opened? c))))

(test "opening a container inside the user's region is a step of the region's window history, and going back closes it and moves the selection on"
  (let-values ([(a b c) (drawer-beside! drawer)])
    (close! b)
    (test-user:press! "s-<right>")
    (check (opened? b))
    (test-user:press! "C-c <left>")
    (check (not (opened? b)))
    (check-equal? "a" (selected))))

(test "selecting a view a kind with no reveal clause hides raises, and the selection stays"
  (let-values ([(a b c) (drawer-beside! shut-drawer)])
    (close! b)
    (check-raises (test-runner:raised-with 'layout:define-container "a kind that hides the view has no reveal clause") (layout:select! b))
    (check-equal? "a" (selected))
    (check (not (opened? b)))))

(test "a reveal clause that leaves its child hidden raises, and the selection stays"
  (let-values ([(a b c) (drawer-beside! stuck-drawer)])
    (close! b)
    (check-raises (test-runner:raised-with 'layout:define-container "a reveal clause left its child hidden") (layout:select! b))
    (check-equal? "a" (selected))))

(test "a shown clause that returns what is not its children is reported once, and its kind shows every child"
  (let ([a (view-named "a")] [b (view-named "b")])
    (layout-test/focus:reset! (row (atom a) (stray '() (atom b))))
    (set! stray? #t)
    (check-equal? '((layout:define-container "a shown clause returned what is not a list of the container's children" (nothing)))
                  (test-runner:shown-reports-during
                    (lambda ()
                      (check-equal? '("a" "b") (remove "echo" (shown)))
                      (check-equal? '("a" "b") (remove "echo" (shown))))))
    (set! stray? #f)))

(test "a shown clause that raises a warning that is also an error is reported once, and its kind shows every child"
  (let ([a (view-named "a")] [b (view-named "b")])
    (check-equal? '((#f "both"))
                  (test-runner:shown-reports-during
                    (lambda ()
                      (layout-test/focus:reset! (row (atom a) (serious-warning '() (atom b))))
                      (check-equal? '("a" "b") (remove "echo" (shown)))
                      (check-equal? '("a" "b") (remove "echo" (shown))))))))

(test "a kind that shows its focused child is passed the child that held the view that left, so C-x 0 keeps the tab"
  (let ([b (view-named "b")] [b2 (view-named "b2")] [c (view-named "c")])
    (layout-test/focus:reset! (one-at-a-time '() (row (atom b) (atom b2)) (atom c)))
    (layout:select! c)
    (layout:select! b)
    (test-user:press! "C-x 0")
    (check-equal? "b2" (selected))
    (check-equal? '("b2") (remove "echo" (shown)))))

(layout-test/focus:reset! (atom (view-named "a")))

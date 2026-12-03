(import (tuna) (test) (test-runner) (views) (buffers) (document) (hooks) (haml) (layout) (test-user) (views-test page))

;; How many of a box's children each view shows; a view not named shows
;; them all.
(define limits (make-weak-eq-hashtable))

(define (children node)
  (let ([acc '()])
    (document:for-each-child node (+ 1 (document:node-start node)) (- (document:node-end node) 1)
      (lambda (child at) (when (document:node? child) (set! acc (cons child acc)))))
    (reverse acc)))

(define (box-shown node view)
  (let ([children (children node)] [n (eq-hashtable-ref limits view #f)])
    (if n (list-head children (min n (length children))) children)))

(define (draw-panel node view) (haml (:div.views-test-panel (views:draw-children view node))))

(define (draw-title node view) (haml (:span.views-test-title "title")))

(define (draw-box node view) (haml (:div.views-test-box (views:draw-children view node))))

(buffers:define-kind title (content atom) (draw draw-title))

(buffers:define-kind panel (content nodes) (stops children) (draw draw-panel))

(buffers:define-kind box (content nodes) (whole) (shown box-shown) (draw draw-box))

(buffers:define-kind plain-box (content nodes) (whole) (draw draw-box))

(define (boxes constructor)
  (buffers:make (buffers:free-name "boxes")
                (apply constructor '() (map (lambda (i) (panel '() (title '()) (title '()))) (iota 4)))))

;; Each panel is 4 positions: its start, two titles and its end; the
;; box's children start at 1.
(define (panel-start i) (+ 1 (* 4 i)))
(define (title-at i) (+ 1 (panel-start i)))

(define page (views-test/page:open 400))

(define (drawn-panels v)
  (length (test-user:elements (views-test/page:view-element page v) "views-test-panel")))

(test "a kind's shown clause draws only the children it returns for the view"
  (let ([v (views:make (boxes box))])
    (eq-hashtable-set! limits v 2)
    (check-equal? 2 (drawn-panels v))
    (eq-hashtable-set! limits v 4)
    (check-equal? 4 (drawn-panels v))))

(test "a kind without the clause draws every child"
  (check-equal? 4 (drawn-panels (views:make (boxes plain-box)))))

(test "a second view of the buffer draws the children its own shown clause returns"
  (let* ([b (boxes box)] [small (views:make b)] [large (views:make b)])
    (eq-hashtable-set! limits small 1)
    (eq-hashtable-set! limits large 3)
    (check-equal? '(1 3) (list (drawn-panels small) (drawn-panels large)))))

(test "the next and previous stops pass over the children a view hides once it is drawn"
  (let ([v (views:make (boxes box))])
    (eq-hashtable-set! limits v 2)
    (drawn-panels v)
    (check-equal? (+ 1 (title-at 1)) (views:next-stop v (title-at 1)))
    (check-equal? #f (views:next-stop v (+ 1 (title-at 1))))
    (check-equal? (+ 1 (title-at 1)) (views:previous-stop v (title-at 3)))
    (eq-hashtable-set! limits v 4)
    (drawn-panels v)
    (check-equal? (title-at 2) (views:next-stop v (+ 1 (title-at 1))))))

(test "point on a child the view hides moves, when the view is drawn, to the nearest stop it shows, and stays off it"
  (let ([v (views:make (boxes box))])
    (views:set-point! v (title-at 3))
    (check-equal? (title-at 3) (views:point v))
    (eq-hashtable-set! limits v 2)
    (drawn-panels v)
    (check-equal? (+ 1 (title-at 1)) (views:point v))
    (views:set-point! v (title-at 3))
    (check-equal? (+ 1 (title-at 1)) (views:point v))))

(test "a view's drawn ranges leave out the children it hides, and another view's keep them"
  (let* ([b (boxes box)] [small (views:make b)] [large (views:make b)] [c (views-test/page:client page)])
    (eq-hashtable-set! limits small 2)
    (views:draw small c)
    (views:draw large c)
    (let ([in? (lambda (v p) (exists (lambda (r) (and (<= (car r) p) (< p (cdr r)))) (views:drawn-ranges v)))])
      (check-equal? '(#t #t #f #f) (map (lambda (i) (in? small (title-at i))) (iota 4)))
      (check-equal? '(#t #t #t #t) (map (lambda (i) (in? large (title-at i))) (iota 4))))))

(test "a change in what a view a page draws hides is told as a change of its drawn ranges, and nothing else is"
  (let ([v (layout:selected-view)] [told 0])
    (views:set-buffer! v (boxes box))
    (hooks:add! views:drawn-ranges-changed (lambda (view buffer) (when (eq? view v) (set! told (+ told 1)))))
    (test-user:settle)
    (test-user:settle)
    (set! told 0)
    (test-user:settle)
    (test-user:settle)
    (check-equal? 0 told)
    (eq-hashtable-set! limits v 1)
    (test-user:settle)
    (test-user:settle)
    (check-equal? 1 told)))

(test "a shown clause that returns what is not a list of the node's children is reported, and every child is drawn"
  (let ([v (views:make (boxes box))])
    (eq-hashtable-set! limits v 'many)
    (let ([reported (test-runner:reports-during (lambda () (check-equal? 4 (drawn-panels v))))])
      (check-equal? 1 (length reported)))))

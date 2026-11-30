(import (tuna) (test) (test-user) (echo-area) (hooks) (options) (buffers) (views) (layout) (layout-split) (jump-history) (pulse)
        (next-error))

(define (list-buffer! name)
  (let ([b (buffers:make name "a list\n")])
    (buffers:with-buffer b (options:set-local! next-error:function (lambda (view n from) (void))))
    b))

(define listing (list-buffer! "*list*"))

(define source (buffers:make "source" "one\ntwo\nthree\n"))

(define other (buffers:make "other" "x\n"))

(define jumped '())

(define (note-jump v) (set! jumped (cons (list (buffers:name (views:buffer v)) (views:point v) (jump-history:place-ranges)) jumped)))

(hooks:add! jump-history:after-jump note-jump)

(define (shown)
  (map (lambda (v) (list (buffers:name (views:buffer v)) (views:point v) (eq? v (layout:selected-view))))
       (filter (lambda (v) (not (buffers:internal-name? (buffers:name (views:buffer v))))) (layout:views))))

(layout:switch-to-buffer listing)

(define lv (layout:selected-view))

(test "from the list's own view, visit-locus shows the place in another view, selects it, records where a new view first showed it, runs after-jump with the ranges, and makes the list the last"
  (views:with-view lv (next-error:visit-locus listing source 5 '((5 8))))
  (check-equal? '(("*list*" 1 #f) ("source" 5 #t)) (shown))
  (check-equal? '(("source" 5 ((5 8)))) jumped)
  (check-equal? (cons source 1) (car (jump-history:places)))
  (check-equal? listing (next-error:last-buffer))
  (set! jumped '()))

(test "from another buffer, visit-locus brings the place to the selected view, which records the buffer it left"
  (let ([sv (layout:selected-view)])
    (layout:switch-to-buffer other)
    (views:with-view sv (next-error:visit-locus listing source 9 '((9 14))))
    (check-equal? (list "source" 9 #t) (list (buffers:name (views:buffer sv)) (views:point sv) (eq? sv (layout:selected-view))))
    (check-equal? (cons other 1) (car (jump-history:places)))
    (check-equal? '(("source" 9 ((9 14)))) jumped)
    (set! jumped '())))

(test "show-locus shows the place in a view other than the selected one, marks the ranges, runs no after-jump and records nothing"
  (layout:select! lv)
  (let ([places (jump-history:places)] [marked '()])
    (define (note-mark next v ranges) (set! marked (cons (list (buffers:name (views:buffer v)) ranges) marked)) (next v ranges))
    (advice-add! pulse:highlight! note-mark)
    (views:with-view lv (next-error:show-locus listing source 1 '((1 4))))
    (advice-remove! pulse:highlight! note-mark)
    (check-equal? (list lv '() '(("source" ((1 4)))) places)
                  (list (layout:selected-view) jumped marked (jump-history:places)))
    (check-equal? 1 (views:point (layout:find-view source)))))

(test "both check their arguments"
  (check-raises assertion-violation? (next-error:visit-locus other source 1 '()))
  (check-raises assertion-violation? (next-error:show-locus listing source 1 'x)))

(test "after C-x 4 4, M-g n from a third buffer goes to the place in the other view, selected, and the view left keeps its buffer and point"
  (buffers:with-buffer listing
    (options:set-local! next-error:function (lambda (view n from) (next-error:visit-locus listing source 9 '((9 14))))))
  (layout:select! lv)
  (layout:switch-to-buffer other)
  (views:set-point! lv 2)
  (layout:display-buffer listing layout:display-in-other-view)
  (test-user:press! "C-x 4 4 M-g n")
  (let ([v (layout:selected-view)])
    (check-equal? (list #f "source" 9) (list (eq? v lv) (buffers:name (views:buffer v)) (views:point v)))
    (check-equal? '("other" 2) (list (buffers:name (views:buffer lv)) (views:point lv)))))

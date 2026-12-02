(import (tuna) (test) (test-runner) (timers) (buffers) (document) (views) (layout) (layout-split) (scratch))

(define (shown v) (let ([b (views:buffer v)]) (and b (buffers:name b))))

(define (settle) (test-runner:wait-for-batch) (test-runner:wait-for-batch))

(test "a fresh layout's view shows *scratch*, which the plugin makes as it starts"
  (test-runner:wait-until (lambda () (equal? "*scratch*" (shown (layout:selected-view)))))
  (check (scratch:scratch? (views:buffer (layout:selected-view)))))

(define (set-root! part)
  (let ([n (document:length (buffers:document layout:buffer))])
    (buffers:replace! layout:buffer 1 (- n 1) (document:from-datum part))))

(define (atom id name) (vector 'views:view (list (cons 'view id) (cons 'buffer name))))

(set-root!
  `(layout-split:container ((direction . column))
     (layout:region ((other-view . #t))
       (layout-split:container ((direction . row)) ,(atom 41 "never made") ,(atom 42 "*scratch*")))
     (layout:region ((dedicated . #t)) ,(atom 43 "sidebar tab"))
     (layout:region ((locked . #t)) ,(atom 44 "locked part"))))
(settle)

(define gone (views:find 41))
(define kept (views:find 42))
(define sidebar (views:find 43))
(define locked (views:find 44))

(test "a view waiting for a buffer that is never made keeps waiting, even once Tuna has idled"
  (timers:set-idle! #t)
  (timers:sleep 1.5)
  (timers:set-idle! #f)
  (settle)
  (check-equal? '(#f "*scratch*" #f #f) (map shown (list gone kept sidebar locked))))

(test "killing *scratch* when it is the only buffer shows a new *scratch* in its view, and only there"
  (let ([old (buffers:find "*scratch*")])
    (buffers:kill! old)
    (settle)
    (check-equal? '(#f "*scratch*" #f #f) (map shown (list gone kept sidebar locked)))
    (check (not (eq? old (views:buffer kept))))
    (check (scratch:scratch? (views:buffer kept)))))

(test "killing the last buffer shows *scratch* in the user's views it emptied; a dedicated region's and a locked part's stay empty"
  (let ([notes (buffers:make "notes" "")])
    (for-each (lambda (v) (views:set-buffer! v notes)) (list gone kept sidebar locked))
    (buffers:kill! (buffers:find "*scratch*"))
    (settle)
    (check-equal? '("notes" "notes" "notes" "notes") (map shown (list gone kept sidebar locked)))
    (buffers:kill! notes)
    (settle)
    (check-equal? '("*scratch*" "*scratch*" #f #f) (map shown (list gone kept sidebar locked)))))

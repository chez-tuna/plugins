(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (buffers) (views) (layout) (echo-area)
        (minibuffer) (completion) (command-picker) (help))

(define a (proced-test:start-sleep!))

(proced-test:only-ours!)

(proced-test:open!)
(proced-test:wait-for-rows 1)

(define (help-shown?)
  (let ([b (buffers:find "*Help*")])
    (and b (exists (lambda (v) (eq? (views:buffer v) b)) (layout:views)) #t)))

(test "? names the main keys, taken from the bindings"
  (test-user:press! "?")
  (check-equal? " n next, p previous, m mark, u unmark, k kill, q quit (type ? for more help)" (proced-test:message))
  (check-equal? #f (help-shown?)))

(test "? again right after describes the mode, as h does"
  (test-user:press! "?")
  (check (help-shown?))
  (layout:select! (find (lambda (v) (eq? (views:buffer v) (proced-test:buffer))) (layout:views)))
  (test-user:settle)
  (buffers:kill! (buffers:find "*Help*"))
  (test-user:press! "h")
  (check (help-shown?)))

(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (buffers) (views) (layout) (echo-area)
        (minibuffer) (completion) (command-picker) (help))

(define a (proced-test:start-sleep!))

(proced-test:only-ours!)

(proced-test:open!)
(proced-test:wait-for-rows 1)

(define (help-shown?)
  (let ([b (buffers:find "*Help*")])
    (and b (exists (lambda (v) (eq? (views:buffer v) b)) (layout:views)) #t)))

(test "C-h m describes the mode, which ? and h, the menu's keys, no longer do"
  (test-user:press! "C-h m")
  (check (help-shown?)))

(import (tuna) (test) (test-runner) (hooks) (tables) (buffers) (views) (layout) (layout-split) (modes) (scratch))

(tables:define-table keymap "Keys.")
(hooks:define-hook hook "Setup.")
(modes:define-major-mode gone-mode (keymap keymap) (hook hook))

(define (settle) (test-runner:wait-for-batch) (test-runner:wait-for-batch))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))

(define a (buffers:find "*scratch*"))
(buffers:replace! a 1 1 "one")
(settle)
(buffers:replace! a 4 4 " two")
(settle)

(define b (scratch:make "*draft*" modes:special))
(buffers:replace! b 1 1 "draft text")
(settle)
(buffers:rename! b "*notes draft*")

(define c (scratch:make "*clean*"))
(buffers:replace! c 1 1 "undone")
(settle)
(buffers:replace! c 1 7 "")
(buffers:set-modified! c #f)

(define d (scratch:make "*odd mode*" gone-mode))

(define transient (buffers:make "transient" "made by no plugin\n"))
(views:set-buffer! (layout-split:split-view! (layout:selected-view) (layout-split:direction row)) transient)
(views:set-buffer! (layout:selected-view) c)
(views:set-buffer! (layout:selected-view) b)
(views:set-buffer! (layout:selected-view) a)
(views:set-point! (layout:selected-view) 5)
(layout:switch-to-buffer d)
(layout:switch-to-buffer c)
(layout:switch-to-buffer b)
(layout:switch-to-buffer a)
(settle)

(test "before the restart"
  (check-equal? '("*scratch*" "*notes draft*" "*clean*" "*odd mode*")
                (map buffers:name (filter scratch:scratch? (buffers:all))))
  (check-equal? 5 (views:point (layout:selected-view))))

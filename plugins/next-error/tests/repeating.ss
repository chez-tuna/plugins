(import (tuna) (test) (test-user) (buffers) (layout) (options) (keys) (tables) (repeat) (next-error))

(define moves '())

(define two (buffers:make "*two*" ""))

(buffers:with-buffer two
  (options:set-local! next-error:function (lambda (shown n from) (set! moves (cons (list n from) moves)))))

(test "with repeat loaded, M-g n n p and M-g M-p M-p M-n go on moving through the list"
  (check (tables:ref keys:repeat-keymaps next-error:repeat-keymap #f))
  (layout:switch-to-buffer two)
  (test-user:press! "M-g n n p")
  (test-user:press! "M-g M-p M-p M-n")
  (check-equal? '((1 point) (1 point) (-1 point) (-1 point) (-1 point) (1 point)) (reverse moves)))

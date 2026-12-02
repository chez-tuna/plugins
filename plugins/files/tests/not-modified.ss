(import (tuna) (test) (test-user) (buffers) (layout) (files) (files-test))

(files-test:write-text! "~/flag.txt" "flag\n")

(define flag (files:visit "~/flag.txt"))

(layout:switch-to-buffer flag)

(define (pressed keys)
  (files-test:take-said!)
  (test-user:press! keys)
  (list (buffers:modified? flag) (files-test:take-said!)))

(test "M-~ marks the buffer unmodified and says Modification-flag cleared, as Emacs's not-modified does"
  (buffers:replace! flag 1 1 "x")
  (check-equal? '(#f ("Modification-flag cleared")) (pressed "M-~")))

(test "C-u M-~ marks the buffer modified, so a save writes it, and says Modification-flag set"
  (check-equal? '(#t ("Modification-flag set")) (pressed "C-u M-~"))
  (files:save-buffer flag)
  (check-equal? "xflag\n" (files-test:read-text "~/flag.txt")))

(test "called from code, files:not-modified marks the buffer unmodified and says nothing"
  (buffers:replace! flag 1 1 "y")
  (files-test:take-said!)
  (files:not-modified flag)
  (check-equal? '(#f ()) (list (buffers:modified? flag) (files-test:take-said!))))

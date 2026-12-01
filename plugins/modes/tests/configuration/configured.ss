(import (tuna) (test) (modes) (buffers) (hooks) (tables) (modes-test text) (modes-test fill))

(define (column b) (buffers:with-buffer b (modes-test/fill:column)))

(test "modes the configuration defines are named as written"
  (check-equal? 'spelling (modes:name (getprop 'modes-test 'spelling)))
  (check (hooks:hook? (tables:ref modes:hooks 'notes-mode #f)))
  (check-equal? '(notes-mode modes-test/text:mode) (modes:ancestry 'notes-mode)))


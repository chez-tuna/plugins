#!tuna
(import (ui))

(define (show-a view) "a")

(ui:define-segment bad (show show-a) (keymap 'keys))

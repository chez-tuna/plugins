#!tuna
(import (ui))

(define (show-a view) "a")

(ui:define-segment bad (show show-a) (show show-a))

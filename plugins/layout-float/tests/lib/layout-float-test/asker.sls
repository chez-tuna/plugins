#!tuna
(import (layout) (buffers))

(define (ask!)
  (layout:display-buffer (or (buffers:find "*asked*") (buffers:make "*asked*" "Name: \n"))))

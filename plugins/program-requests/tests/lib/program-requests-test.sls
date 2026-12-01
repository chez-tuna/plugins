#!tuna
(import (program-requests))

(define kind (program-requests:define-kind "second" '() (lambda (request) #f) program-requests:refuse!))

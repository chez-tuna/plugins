#!tuna
(import (tuna) (transient-test))

(define (group name) (find (lambda (g) (and (pair? g) (equal? (car g) name))) (transient-test:menu)))

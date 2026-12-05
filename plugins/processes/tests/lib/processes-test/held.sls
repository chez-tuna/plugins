#!tuna
(import (test) (test-runner))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (new-home name)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home "held/init.ss")
    home))

(define (in-home home file) (string-append home "/" file))

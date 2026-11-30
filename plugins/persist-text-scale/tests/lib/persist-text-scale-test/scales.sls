#!tuna
(import (buffers) (files) (views) (modes) (options))

(define (home-file name) (string-append (getenv "HOME") "/" name))

(define (write-file! name text)
  (call-with-output-file (home-file name) (lambda (p) (put-string p text)) 'replace))

(define (own-scale b)
  (buffers:with-buffer b (and (options:local? views:text-scale) (views:text-scale))))

(define (adjust! b steps)
  (let ([v (views:make b)])
    (views:with-view v (if (eqv? steps 0) (views:text-scale-reset) (views:text-scale-increase steps)))
    (views:drop! v)))

(define (visit name) (files:visit (home-file name)))

(define (named name)
  (let ([b (buffers:make name "text\n")])
    (modes:set-major-mode modes:fundamental b)
    b))

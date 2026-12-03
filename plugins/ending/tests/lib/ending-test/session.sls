#!tuna
;; A file, since what is noted as Tuna ends must outlive the process.
(define (note! text)
  (call-with-output-file (string-append (getenv "HOME") "/events")
    (lambda (p) (put-string p text) (newline p))
    'append))

(define (noting reply) (lambda (question) (note! (string-append "asked: " question)) reply))

(define (noting-entry question) (lambda (verb) (note! (format "called with ~a" verb)) question))

#!tuna
(import (buffers) (document) (views))

(define (lines n)
  (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota n))))

(define (line-of view position)
  (document:line (buffers:document (views:buffer view)) position))

(define (line-start view line)
  (document:line-start (buffers:document (views:buffer view)) line))

(define (position-of view text)
  (let ([doc (buffers:document (views:buffer view))])
    (let loop ([p 0])
      (cond
        [(> (+ p (string-length text)) (document:length doc)) (error 'position-of "not in the buffer" text)]
        [(equal? text (buffers:text-between doc p (+ p (string-length text)))) p]
        [else (loop (+ p 1))]))))

(import (test) (files system))

;; A guard with no clause for a condition re-enters the body that raised
;; it, to raise it again there, so the body's winders run twice.
(define (passing-a-guard thunk)
  (guard (c [(symbol? c) c])
    (guard (c [(string? c) 'inner])
      (thunk))))

(test "a condition raised inside call-with-c-string that passes a guard with no clause for it frees the string's memory once"
  (do ([i 0 (+ i 1)]) ((= i 100))
    (check-equal? 'raised (passing-a-guard (lambda () (call-with-c-string "/tmp" (lambda (p) (raise 'raised))))))))

(test "a body resumed by a handler after such a guard still reads its string"
  (check-equal? "/tmp"
    (with-exception-handler (lambda (c) 'resumed)
      (lambda ()
        (guard (c [(string? c) 'inner])
          (call-with-c-string "/tmp" (lambda (p) (raise-continuable 'raised) (c-string->string p))))))))

(test "call-with-buffer gives C a buffer that a raise passing such a guard frees once"
  (do ([i 0 (+ i 1)]) ((= i 100))
    (check-equal? 'raised (passing-a-guard (lambda () (call-with-buffer 64 (lambda (b) (raise 'raised))))))))

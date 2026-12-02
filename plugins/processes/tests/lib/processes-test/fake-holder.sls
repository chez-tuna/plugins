#!tuna
(import (unix-socket) (rename (only (chezscheme) fork-thread) (fork-thread chez:fork-thread)))

;; A holder of a later protocol version: it answers hello, which keeps its
;; meaning in every version, and takes a stop.
(define-record-type (%fake make-fake fake?)
  (sealed #t)
  (fields (mutable stopped?) (mutable hellos)))

(define (%frame type datum)
  (let* ([payload (string->utf8 (format "~s" datum))] [n (bytevector-length payload)] [bv (make-bytevector (+ 5 n))])
    (bytevector-u8-set! bv 0 type)
    (bytevector-u32-set! bv 1 n (endianness big))
    (bytevector-copy! payload 0 bv 5 n)
    bv))

(define (%receive s n)
  (let loop ([got (bytevector)])
    (if (= (bytevector-length got) n)
        got
        (let ([part (unix-socket-receive s (- n (bytevector-length got)))])
          (if (eof-object? part)
              part
              (let ([joined (make-bytevector (+ (bytevector-length got) (bytevector-length part)))])
                (bytevector-copy! got 0 joined 0 (bytevector-length got))
                (bytevector-copy! part 0 joined (bytevector-length got) (bytevector-length part))
                (loop joined)))))))

(define (%read-type s)
  (let ([head (%receive s 5)])
    (if (eof-object? head)
        head
        (let ([n (bytevector-u32-ref head 1 (endianness big))])
          (unless (= n 0) (%receive s n))
          (bytevector-u8-ref head 0)))))

(define (start path)
  (let ([fake (make-fake #f 0)] [listener (unix-listen path)])
    (chez:fork-thread
      (lambda ()
        (let accept ()
          (let ([s (unix-socket-accept listener)])
            (when (eqv? (%read-type s) 1)
              (%fake-hellos-set! fake (+ 1 (%fake-hellos fake)))
              (unix-socket-send s (%frame 1 '(tuna-held 999 pid 1 command ("fake-holder") starter (fake)))))
            (let ([next (%read-type s)])
              (unix-socket-close! s)
              (cond
                [(eqv? next 7)
                 (%fake-stopped?-set! fake #t)
                 (unix-socket-close! listener)
                 (delete-file path)]
                [else (accept)]))))))
    fake))

(define (stopped? fake) (%fake-stopped? fake))

(define (hellos fake) (%fake-hellos fake))

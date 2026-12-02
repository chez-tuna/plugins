(library (files system)
  (export call-with-c-string call-with-buffer c-string->string raise-system-failure)
  (import (chezscheme))

  ;; C reads and writes Scheme bytevectors that never move, which the
  ;; collector frees: foreign memory freed by a winder is freed twice,
  ;; since a guard with no clause for a condition raised inside the body
  ;; re-enters it to raise again, and the winder runs again on the way out.
  (define (call-with-address bv proc)
    (call-with-values (lambda () (proc (object->reference-address bv)))
      (lambda results
        (keep-live bv)
        (apply values results))))

  (define (call-with-buffer n proc)
    (call-with-address (make-immobile-bytevector n 0) proc))

  (define (call-with-c-string s proc)
    (let* ([bv (string->utf8 s)]
           [n (bytevector-length bv)]
           [c (make-immobile-bytevector (fx+ n 1) 0)])
      (bytevector-copy! bv 0 c 0 n)
      (call-with-address c proc)))

  (define (c-string->string p)
    (let ([n (let loop ([i 0]) (if (fx= (foreign-ref 'unsigned-8 p i) 0) i (loop (fx+ i 1))))])
      (let ([bv (make-bytevector n)])
        (do ([i 0 (fx+ i 1)]) ((fx= i n))
          (bytevector-u8-set! bv i (foreign-ref 'unsigned-8 p i)))
        (utf8->string bv))))

  (define c-strerror-r
    (begin
      (load-shared-object #f)
      (foreign-procedure "strerror_r" (int uptr size_t) uptr)))

  (define enoent 2)

  ;; Worded as Chez's own file procedures word a failure, so the user
  ;; reads one form whichever raised it.
  (define (raise-system-failure who path errno)
    (let ([reason (call-with-buffer 256 (lambda (buffer) (c-string->string (c-strerror-r errno buffer 256))))])
      (raise (condition (if (fx= errno enoent) (make-i/o-file-does-not-exist-error path) (make-i/o-filename-error path))
                        (make-who-condition who) (make-format-condition)
                        (make-message-condition "failed for ~a: ~(~a~)")
                        (make-irritants-condition (list path reason)))))))

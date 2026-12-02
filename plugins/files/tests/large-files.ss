(import (tuna) (test) (hooks) (options) (ask) (buffers) (modes) (files) (files disk) (files-test)
        (rename (only (chezscheme) collect-request-handler) (collect-request-handler chez:collect-request-handler)))

(define (canceled-by who) (lambda (c) (and (files:canceled-condition? c) (eq? who (condition-who c)))))

(define (pressing! key) (options:set! ask:multiple-choice-reader (files-test:pressing key)))

(define visited '())

(hooks:add! files:after-visit (lambda (b) (set! visited (cons (buffers:name b) visited))))

(define (take-visited!) (let ([v (reverse visited)]) (set! visited '()) v))

(define (literal? b) (text-format-literal? (files:text-format b)))

;; Lines of text, so the file is text to every check but its size.
(define (text-bytes size)
  (let ([bytes (make-bytevector size (char->integer #\a))])
    (do ([i 79 (+ i 80)]) ((>= i size) bytes)
      (bytevector-u8-set! bytes i 10))))

;; Every byte value, NUL included, as in a program.
(define (binary-bytes size)
  (let ([bytes (make-bytevector size)])
    (do ([i 0 (+ i 1)]) ((= i size) bytes)
      (bytevector-u8-set! bytes i (fxand (fx* i 7919) 255)))))

(define (latin-1 bytes)
  (let ([s (make-string (bytevector-length bytes))])
    (do ([i 0 (+ i 1)]) ((= i (bytevector-length bytes)) s)
      (string-set! s i (integer->char (bytevector-u8-ref bytes i))))))

(define (full-collect!)
  (parameterize ([chez:collect-request-handler
                  (lambda () (collect (collect-maximum-generation) (collect-maximum-generation)))])
    (collect-rendezvous)
    (collect-rendezvous)))

(files-test:write-bytes! "~/program" (binary-bytes 8000000))

;; First, since a buffer killed earlier frees its memory some time after
;; its kill, which would hide some of this visit's.
(test "l opens a binary literally, keeping under two bytes for each byte of the file, where its bytes read as text took about forty"
  (pressing! "l")
  (full-collect!)
  (let* ([before (bytes-allocated)] [b (files:visit "~/program")])
    (full-collect!)
    (let ([per-byte (/ (- (bytes-allocated) before) 8000000.)])
      (check (< per-byte 2.))
      (check-equal? '(("File program is binary (7.6 MiB), really open? ") #t ())
        (list (files-test:questions) (literal? b) (take-visited!)))
      (check (string=? (latin-1 (binary-bytes 8000000)) (files-test:text b)))
      (buffers:kill! b))))

(files-test:write-bytes! "~/big.log" (text-bytes 11000000))

(test "a file over files:large-file-threshold asks before it is read, as Emacs's abort-if-file-too-large: n opens nothing"
  (pressing! "n")
  (check-raises (canceled-by 'files:visit) (files:visit "~/big.log"))
  (check-equal? '("File big.log is large (10 MiB), really open? ") (files-test:questions))
  (check-equal? '(("y" "yes") ("n" "no") ("l" "literally")) (files-test:offered))
  (check-equal? '(#f ()) (list (files:buffer-visiting (files-test:expand "~/big.log")) (take-visited!))))

(test "y opens it as text, as any visit does"
  (pressing! "y")
  (let ([b (files:visit "~/big.log")])
    (check-equal? '("File big.log is large (10 MiB), really open? ") (files-test:questions))
    (check-equal? '(11000000 #f ("big.log")) (list (string-length (files-test:text b)) (literal? b) (take-visited!)))
    (check-equal? (list b '()) (list (files:visit "~/big.log") (files-test:questions)))
    (buffers:kill! b)))

(test "l opens it literally: each byte one character, fundamental mode, and no files:after-visit entry runs"
  (pressing! "l")
  (let ([b (files:visit "~/big.log")])
    (check-equal? '("File big.log is large (10 MiB), really open? ") (files-test:questions))
    (check-equal? '(11000000 #t ()) (list (string-length (files-test:text b)) (literal? b) (take-visited!)))
    (check-equal? modes:fundamental (modes:major-mode b))
    (buffers:kill! b)))

(test "with files:large-file-threshold #f a large file is read without asking"
  (options:set! files:large-file-threshold #f)
  (let ([b (files:visit "~/big.log")])
    (check-equal? '(() #f ("big.log")) (list (files-test:questions) (literal? b) (take-visited!)))
    (buffers:kill! b))
  (options:set! files:large-file-threshold 10000000))

(files-test:write-bytes! "~/blob.bin" (binary-bytes 2000000))

(test "a binary file is not offered y, whatever its size: n opens nothing"
  (options:set! files:large-file-threshold #f)
  (pressing! "n")
  (check-raises (canceled-by 'files:visit) (files:visit "~/blob.bin"))
  (check-equal? '("File blob.bin is binary (1.9 MiB), really open? ") (files-test:questions))
  (check-equal? '(("n" "no") ("l" "literally")) (files-test:offered))
  (check-equal? #f (files:buffer-visiting (files-test:expand "~/blob.bin")))
  (options:set! files:large-file-threshold 10000000))

(test "a file read literally is written back byte for byte, with no final line break or trimming, and a character that is no byte is refused"
  (options:set! files:require-final-newline #t)
  (options:set! files:trim-trailing-whitespace? #t)
  (pressing! "l")
  (let ([b (files:visit "~/blob.bin")] [bytes (binary-bytes 2000000)])
    (buffers:replace! b 1 2 "\xE9;")
    (files:save-buffer b)
    (bytevector-u8-set! bytes 0 #xE9)
    (check (bytevector=? bytes (files-test:read-bytes "~/blob.bin")))
    (buffers:replace! b 1 2 "\x4E2D;")
    (check-raises i/o-error? (files:save-buffer b))
    (check (bytevector=? bytes (files-test:read-bytes "~/blob.bin")))
    (files-test:questions)
    (buffers:set-modified! b #f)
    (buffers:kill! b))
  (options:set! files:require-final-newline #f)
  (options:set! files:trim-trailing-whitespace? #f))

(test "a file read literally is read again literally, and files:after-revert runs, as Emacs's after-revert-hook does for it"
  (let ([reverted '()])
    (define (note b) (set! reverted (cons b reverted)))
    (hooks:add! files:after-revert note)
    (files-test:write-bytes! "~/reread.bin" (binary-bytes 5000))
    (pressing! "l")
    (let ([b (files:visit "~/reread.bin")])
      (files-test:write-bytes! "~/reread.bin" #vu8(0 1 255 10))
      (files:revert-from-file b)
      (check-equal? (list (latin-1 #vu8(0 1 255 10)) #t (list b)) (list (files-test:text b) (literal? b) reverted))
      (files-test:questions)
      (buffers:kill! b))
    (hooks:remove! files:after-revert note)))

(test "a binary of no more than 4 KiB is read as text without asking"
  (files-test:write-bytes! "~/small.bin" (binary-bytes 4096))
  (let ([b (files:visit "~/small.bin")])
    (check-equal? '(() #f ("small.bin")) (list (files-test:questions) (literal? b) (take-visited!)))
    (buffers:kill! b)))

;; Russian in cp1251: most bytes are not UTF-8, and none is NUL.
(define (cyrillic-bytes size)
  (let ([bytes (make-bytevector size)])
    (do ([i 0 (+ i 1)]) ((= i size) bytes)
      (bytevector-u8-set! bytes i (if (= (mod i 8) 7) 32 (+ #xE0 (mod i 32)))))))

(test "a file is binary by Git's rule alone, a NUL among its first 8,000 bytes: text in another encoding, without one, is read as text without asking"
  (files-test:write-bytes! "~/russian.txt" (cyrillic-bytes 20000))
  (let ([b (files:visit "~/russian.txt")])
    (check-equal? '(() #f ("russian.txt")) (list (files-test:questions) (literal? b) (take-visited!)))
    (buffers:kill! b)))

(test "files:visit-literally opens any file literally, as Emacs's find-file-literally: a byte-order mark and the CRs of CR LF ends are characters, and no files:after-visit entry runs"
  (files-test:write-bytes! "~/marked.txt" (string->utf8 "\xFEFF;a\r\nb\r\n"))
  (let ([b (files:visit-literally "~/marked.txt")])
    (check-equal? (list (latin-1 (string->utf8 "\xFEFF;a\r\nb\r\n")) #t '() '())
                  (list (files-test:text b) (literal? b) (files-test:questions) (take-visited!)))
    (check-equal? b (files:visit-literally "~/marked.txt"))
    (buffers:kill! b))
  (let ([b (files:visit-literally "~/unwritten.bin")])
    (check-equal? '("" #t) (list (files-test:text b) (literal? b)))
    (buffers:replace! b 1 1 "\xE9;")
    (files:save-buffer b)
    (check (bytevector=? #vu8(#xE9) (files-test:read-bytes "~/unwritten.bin")))
    (buffers:kill! b)))

(test "a file whose start is text but whose bytes are not is asked about once read: n opens nothing, l opens it literally"
  (let ([bytes (make-bytevector 208000 #xFF)])
    (bytevector-copy! (text-bytes 8000) 0 bytes 0 8000)
    (files-test:write-bytes! "~/archive.sh" bytes)
    (pressing! "n")
    (check-raises (canceled-by 'files:visit) (files:visit "~/archive.sh"))
    (check-equal? '("File archive.sh is binary (203 KiB), really open? ") (files-test:questions))
    (check-equal? #f (files:buffer-visiting (files-test:expand "~/archive.sh")))
    (pressing! "l")
    (let ([b (files:visit "~/archive.sh")])
      (check-equal? '(#t 208000) (list (literal? b) (string-length (files-test:text b))))
      (buffers:kill! b))
    (files-test:questions)))

(test "files:visit-temporarily never asks: a file files:visit would ask about raises files:confirmation-needed-condition? and opens nothing"
  (for-each
    (lambda (path message)
      (check-raises (lambda (c) (and (files:confirmation-needed-condition? c) (equal? message (condition-message c))))
        (files:visit-temporarily path))
      (check-equal? #f (files:buffer-visiting (files-test:expand path))))
    '("~/big.log" "~/blob.bin" "~/archive.sh")
    '("File big.log is large (10 MiB), so it is not opened without asking"
      "File blob.bin is binary (1.9 MiB), so it is not opened without asking"
      "File archive.sh is binary (203 KiB), so it is not opened without asking"))
  (check-equal? '() (files-test:questions)))

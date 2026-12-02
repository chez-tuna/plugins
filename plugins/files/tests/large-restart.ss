(import (tuna) (test) (test-runner) (processes))

(define (read-lines file)
  (if (file-exists? file)
      (call-with-input-file file
        (lambda (p) (let loop () (let ([line (get-line p)]) (if (eof-object? line) '() (cons line (loop)))))))
      '()))

(define (start-with home configuration)
  (test-runner:make-home! home configuration)
  (when (file-exists? (string-append home "/events")) (delete-file (string-append home "/events")))
  (let-values ([(status output errors)
                (processes:run (car (command-line)) '() ""
                  (processes:options [directory home] [environment (test-runner:home-environment home)] [separate-stderr #t]))])
    (check-equal? 0 status)
    (check-equal? "" (utf8->string errors))
    (read-lines (string-append home "/events"))))

(define (write-bytes! file bytes)
  (call-with-port (open-file-output-port file (file-options no-fail)) (lambda (p) (put-bytevector p bytes))))

(define (text-bytes size)
  (let ([bytes (make-bytevector size (char->integer #\a))])
    (do ([i 79 (+ i 80)]) ((>= i size) bytes)
      (bytevector-u8-set! bytes i 10))))

(define (binary-bytes size)
  (let ([bytes (make-bytevector size)])
    (do ([i 0 (+ i 1)]) ((= i size) bytes)
      (bytevector-u8-set! bytes i (fxand (fx* i 7919) 255)))))

(test "a restart opens each file as it was opened, without asking: a large file opened with y as text, a binary opened with l literally; a file opened as text that has turned binary stays closed, as does a file opened literally that is gone, and a refused file was never open"
  (let ([home (string-append (getenv "HOME") "/large")])
    (test-runner:make-home! home)
    (write-bytes! (string-append home "/big.log") (text-bytes 11000000))
    (write-bytes! (string-append home "/blob.bin") (binary-bytes 100000))
    (write-bytes! (string-append home "/turned.txt") (text-bytes 100))
    (write-bytes! (string-append home "/refused.bin") (binary-bytes 100000))
    (write-bytes! (string-append home "/gone.bin") (binary-bytes 100000))
    (check-equal? '("asked: File big.log is large (10 MiB), really open? y"
                    "asked: File blob.bin is binary (98 KiB), really open? l"
                    "asked: File refused.bin is binary (98 KiB), really open? n"
                    "refused: refused.bin"
                    "asked: File gone.bin is binary (98 KiB), really open? l")
                  (start-with home "large-restart/first.ss"))
    (write-bytes! (string-append home "/turned.txt") (binary-bytes 5000))
    (delete-file (string-append home "/gone.bin"))
    (check-equal? '("said: File turned.txt is binary (4.9 KiB), so it is not opened without asking"
                    "said: File ~/gone.bin no longer exists, so it is not opened"
                    "open: big.log as text 11000000"
                    "open: blob.bin literally 100000")
                  (start-with home "large-restart/second.ss"))))

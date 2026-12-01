#!tuna

(define (home-file name) (string-append (getenv "HOME") "/" name))

(define (write-file! name text)
  (let loop ([i 0])
    (cond
      [(fx= i (string-length name)) (void)]
      [(char=? (string-ref name i) #\/)
       (let ([folder (home-file (substring name 0 i))])
         (unless (file-exists? folder) (mkdir folder)))
       (loop (fx+ i 1))]
      [else (loop (fx+ i 1))]))
  (call-with-output-file (home-file name) (lambda (p) (put-string p text)) 'replace))

(define (read-file name) (call-with-input-file (home-file name) get-string-all))

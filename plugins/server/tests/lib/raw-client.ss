(define-values (libraries path) (apply values (command-line-arguments)))

(library-directories
  (map (lambda (id)
         (cons (string-append libraries "/" id "/src") (string-append libraries "/" id "/build/obj/src")))
       '("chez-unix-socket" "chez-json-rpc" "chez-json")))

(import (unix-socket) (json) (json-rpc framing))

(define s (unix-connect path))
(define reader (make-line-reader))
(define seen '())
(define asked '())

(define (string-index-of text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (cond
        [(> (+ i m) n) #f]
        [(string=? (substring text i (+ i m)) part) i]
        [else (loop (+ i 1))]))))

(define (read-lines!)
  (unless (unix-socket-wait-input s 20)
    (error 'raw-client "no line within 20 s"))
  (let ([piece (unix-socket-receive s 65536)])
    (when (eof-object? piece)
      (error 'raw-client "the server ended the connection"))
    (for-each
      (lambda (line)
        (let ([text (utf8->string (car line))])
          (put-string (current-output-port) text)
          (newline (current-output-port))
          (flush-output-port (current-output-port))
          (set! seen (cons (bytevector->json (car line)) seen))))
      (line-reader-read! reader piece))))

(define (answered? id)
  (exists (lambda (m) (and (assoc "id" m) (equal? (cdr (assoc "id" m)) id) (not (assoc "method" m)))) seen))

(let loop ()
  (let ([line (get-line (current-input-port))])
    (cond
      [(eof-object? line)
       (let wait () (unless (for-all answered? asked) (read-lines!) (wait)))]
      [(string=? line "close") (unix-socket-close! s) (exit 0)]
      [(and (> (string-length line) 9) (string=? (substring line 0 9) "wait-for "))
       (let ([part (substring line 9 (string-length line))])
         (let wait ()
           (unless (exists (lambda (m) (string-index-of (json->string m) part)) seen)
             (read-lines!)
             (wait))))
       (loop)]
      [else
       (let ([m (string->json line)])
         (when (assoc "id" m) (set! asked (cons (cdr (assoc "id" m)) asked))))
       (unix-socket-send s (string->utf8 (string-append line "\n")))
       (loop)])))

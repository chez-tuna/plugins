(library (voice transcript)
  (export transcribe clean-text)
  (import (chezscheme))

  (define longest-tag 16)

  (define (tag-char? c)
    (or (char-alphabetic? c) (char-numeric? c) (char=? c #\-) (char=? c #\_)))

  (define (closed-tag-end text i)
    (let ([n (string-length text)])
      (let loop ([j (fx+ i 1)])
        (cond
          [(or (fx= j n) (fx> (fx- j i) longest-tag)) #f]
          [(char=? (string-ref text j) #\>) (and (fx> j (fx+ i 1)) j)]
          [(tag-char? (string-ref text j)) (loop (fx+ j 1))]
          [else #f]))))

  (define (open-tag-start text)
    (let ([n (string-length text)])
      (let loop ([i (fx- n 1)])
        (cond
          [(or (fx< i 0) (fx>= (fx- n i) longest-tag)) #f]
          [(char=? (string-ref text i) #\<) i]
          [(tag-char? (string-ref text i)) (loop (fx- i 1))]
          [else #f]))))

  (define (whitespace-start text end start)
    (let loop ([i end])
      (if (and (fx> i start) (char-whitespace? (string-ref text (fx- i 1)))) (loop (fx- i 1)) i)))

  (define (remove-tags text)
    (let ([out (open-output-string)] [n (string-length text)])
      (let loop ([i 0] [from 0])
        (cond
          [(fx= i n)
           (put-string out text from (fx- n from))
           (get-output-string out)]
          [(and (char=? (string-ref text i) #\<) (closed-tag-end text i))
           => (lambda (end)
                (put-string out text from (fx- (whitespace-start text i from) from))
                (loop (fx+ end 1) (fx+ end 1)))]
          [else (loop (fx+ i 1) from)]))))

  ;; The model writes a language tag such as <en-US> after a sentence's
  ;; punctuation, and a feed's text may end inside one, or in the space
  ;; before one.
  (define (clean-text text last?)
    (let* ([open (and (not last?) (open-tag-start text))]
           [body (remove-tags (if open (substring text 0 open) text))]
           [keep (whitespace-start body (string-length body) 0)])
      (values (substring body 0 keep)
              (if last?
                  ""
                  (string-append (substring body keep (string-length body))
                                 (if open (substring text open (string-length text)) ""))))))

  (define (transcribe receive emit feed finish)
    (let loop ([held ""])
      (let ([message (receive)])
        (cond
          [(eq? message 'end)
           (let-values ([(text rest) (clean-text (string-append held (finish)) #t)])
             (unless (string=? text "") (emit (cons 'text text))))]
          [(and (pair? message) (eq? (car message) 'audio))
           (let-values ([(text rest) (clean-text (string-append held (feed (cdr message))) #f)])
             (unless (string=? text "") (emit (cons 'text text)))
             (loop rest))]
          [else (loop held)])))))

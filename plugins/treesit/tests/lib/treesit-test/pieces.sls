#!tuna
(import (options) (languages) (treesit) (python) (treesit highlight) (treesit-test) (treesit-test session))

(define grammar (treesit:grammar-file python:python))

(define excluded (options:default treesit:excluded-captures))

(define (open text) (treesit-test/session:open grammar text (treesit-test/session:shipped) excluded))

(define settle! treesit-test/session:settle!)
(define step! treesit-test/session:step!)
(define replace! treesit-test/session:replace!)
(define text-of treesit-test/session:text)

(define (line-count text)
  (let loop ([i 0] [k 0])
    (if (= i (string-length text)) k (loop (+ i 1) (if (char=? (string-ref text i) #\newline) (+ k 1) k)))))

(define (line-start text line)
  (let loop ([i 0] [l 0])
    (cond
      [(= l line) i]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ l 1))]
      [else (loop (+ i 1) l)])))

(define (overlap? a b) (and (< (car a) (cadr b)) (< (car b) (cadr a))))

(define (drawn-around s line)
  (cons (line-start (text-of s) (max 0 (- line 20)))
        (line-start (text-of s) (min (line-count (text-of s)) (+ line 40)))))

(define (%edited s line typed)
  (let* ([at (line-start (text-of s) line)]
         [drawn (drawn-around s line)]
         [from (car drawn)]
         [to (+ (cdr drawn) (string-length typed))])
    (treesit-test/session:set-drawn! s (list (cons from to)))
    (replace! s at at typed)
    (let-values ([(first more) (step! s)])
      (let* ([rest (if more (settle! s) '())]
             [whole? (= (string-length (text-of s))
                        (fold-left (lambda (sum r) (+ sum (- (cadr r) (car r)))) 0 (cons first rest)))]
             [failed (filter cdr
                       (list
                         (cons 'first-inside-drawn (not (and first (<= from (car first)) (<= (cadr first) to))))
                         (cons 'first-whole-drawn (and whole? (not (equal? first (list from to)))))
                         (cons 'later-outside-first (exists (lambda (r) (overlap? r first)) rest))
                         (cons 'later-in-pieces (exists (lambda (r) (> (- (cadr r) (car r)) piece-size)) rest))
                         (cons 'fresh (treesit-test/session:fresh-difference s))))])
        (list whole? (map car failed) at)))))

(define (%revert! s edited typed)
  (let ([at (caddr edited)])
    (replace! s at (+ at (string-length typed)) "")
    (settle! s)))

(define (edit-case s line typed)
  (let ([edited (%edited s line typed)])
    (%revert! s edited typed)
    (list (car edited) (cadr edited))))

;; The last line's edit is left made: undoing it would highlight the
;; whole text again, for a session its caller is done with.
(define (edit-cases s lines typed)
  (let ([results (let loop ([lines lines])
                   (if (null? lines)
                       '()
                       (let ([edited (%edited s (car lines) typed)])
                         (unless (null? (cdr lines)) (%revert! s edited typed))
                         (cons edited (loop (cdr lines))))))])
    (list (length (filter car results)) (length results)
          (apply append (map (lambda (r line) (if (null? (cadr r)) '() (list (cons line (cadr r))))) results lines)))))

(define (spaced-lines text count)
  (let ([lines (line-count text)])
    (map (lambda (k) (quotient (* k lines) (+ count 1))) (cdr (iota (+ count 1))))))

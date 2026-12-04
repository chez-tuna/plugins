#!tuna
(import (timers) (processes))

;; The pids are renamed into place, so a reader never sees half of them.
(define (%arguments file before child after)
  (list "-c" (format "~a~a & echo $$ $! >'~a.new' && mv '~a.new' '~a'~a" before child file file file after)))

(define (staying file) (%arguments file "" "sleep 600" "; wait"))

(define (leaving file seconds) (%arguments file "" (format "sleep ~a" seconds) ""))

(define (ignoring-hangup file) (%arguments file "trap '' HUP; " "sleep 600" "; wait"))

(define (leaving-ignoring-hangup file) (%arguments file "trap '' HUP; " "sleep 600" ""))

;; The child writes the pids itself once it has left the group, which
;; perl takes a moment to start and do.
(define (leaving-group file)
  (list "-c"
    (format "perl -MPOSIX -e 'POSIX::setsid(); exec @ARGV' sh -c 'echo $PPID $$ >\"$0.new\" && mv \"$0.new\" \"$0\" && exec sleep 600' '~a' & wait"
      file)))

(define (pids file)
  (and (file-exists? file)
       (let ([pids (call-with-input-file file (lambda (p) (list (read p) (read p))))])
         (and (for-all fixnum? pids) pids))))

(define (wait-for-pids file)
  (let wait ([tries 3000])
    (cond
      [(pids file)]
      [(zero? tries) (errorf 'family:wait-for-pids "~a was not written" file)]
      [else (timers:sleep 0.01) (wait (- tries 1))])))

;; ps prints a field of the process, and nothing for one that is gone.
(define (%ps-field pid field)
  (let-values ([(status output errors) (processes:run "ps" (list "-o" (string-append field "=") "-p" (number->string pid)))])
    (let ([words (let loop ([chars (string->list (utf8->string output))] [word '()] [words '()])
                   (define (with-word) (if (null? word) words (cons (list->string (reverse word)) words)))
                   (cond
                     [(null? chars) (reverse (with-word))]
                     [(char-whitespace? (car chars)) (loop (cdr chars) '() (with-word))]
                     [else (loop (cdr chars) (cons (car chars) word) words)]))])
      (and (pair? words) (car words)))))

;; A zombie is listed until its parent reaps it.
(define (running? pid)
  (let ([state (%ps-field pid "stat")])
    (and state (not (char=? (string-ref state 0) #\Z)))))

#!tuna
(import (timers))

;; The pids are renamed into place, so a reader never sees half of them.
(define (%arguments file before child after)
  (list "-c" (format "~a~a & echo $$ $! >'~a.new' && mv '~a.new' '~a'~a" before child file file file after)))

(define (staying file) (%arguments file "" "sleep 600" "; wait"))

(define (leaving file seconds) (%arguments file "" (format "sleep ~a" seconds) ""))

(define (ignoring-hangup file) (%arguments file "trap '' HUP; " "sleep 600" "; wait"))

(define (leaving-ignoring-hangup file) (%arguments file "trap '' HUP; " "sleep 600" ""))

(define (leaving-group file) (%arguments file "" "setsid sleep 600" "; wait"))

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

;; A zombie keeps its /proc entry until its parent reaps it.
(define (running? pid)
  (let ([line (guard (c [(i/o-error? c) #f])
                (call-with-input-file (format "/proc/~a/stat" pid) get-line))])
    (and (string? line)
         (let find-end ([i (fx- (string-length line) 1)])
           (if (char=? (string-ref line i) #\))
               (not (memv (string-ref line (fx+ i 2)) '(#\Z #\X)))
               (find-end (fx- i 1)))))))

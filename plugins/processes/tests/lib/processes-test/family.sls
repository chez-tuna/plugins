#!tuna
(import (timers) (processes))

;; The pids are renamed into place, so a reader never sees half of them.
(define (%arguments file before child after)
  (list "-c" (format "~a~a & echo $$ $! >'~a.new' && mv '~a.new' '~a'~a" before child file file file after)))

(define (staying file) (%arguments file "" "sleep 600" "; wait"))

;; The shell and its child each name the file in their arguments, so ps
;; finds both, whether or not the shell got as far as writing the pids.
(define (marked file) (%arguments file "" (format "sh -c 'sleep 600; :' '~a'" file) "; wait"))

(define (mentioning part)
  (let-values ([(status output errors) (processes:run "ps" '("-A" "-o" "command="))])
    (let ([port (open-string-input-port (utf8->string output))])
      (let loop ([found '()])
        (let ([line (get-line port)])
          (cond
            [(eof-object? line) (reverse found)]
            [(%contains? line part) (loop (cons line found))]
            [else (loop found)]))))))

(define (%contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n) (or (string=? part (substring s i (+ i m))) (loop (+ i 1)))))))

(define (leaving file seconds) (%arguments file "" (format "sleep ~a" seconds) ""))

;; The shell notes each hang-up it is sent, and its child ignores them, so
;; only a SIGKILL ends the group. A hang-up ends wait, so the shell waits
;; again while its child lives.
(define (ignoring-hangup file)
  (list "-c"
    (format "trap '' HUP; sleep 600 & trap 'echo hup >>\"~a.signals\"' HUP; echo $$ $! >'~a.new' && mv '~a.new' '~a'; while kill -0 $! 2>/dev/null; do wait; done"
            file file file file)))

(define (signals file)
  (let ([path (string-append file ".signals")])
    (if (file-exists? path)
        (call-with-input-file path (lambda (p) (let loop ([acc '()]) (let ([x (read p)]) (if (eof-object? x) (reverse acc) (loop (cons x acc)))))))
        '())))

(define (leaving-ignoring-hangup file) (%arguments file "trap '' HUP; " "sleep 600" ""))

;; The member writes the pids once its trap is set, and its child ignores
;; hang-ups, so a hang-up is noted and only a SIGKILL ends the group. The
;; leader ends once they are written, or after ten seconds.
(define (leaving-noting-hangup file)
  (list "-c" "sh -c \"$1\" \"$2\" & i=0; while [ ! -e \"$2\" ] && [ $i -lt 1000 ]; do sleep 0.01; i=$((i + 1)); done" "sh"
        (string-append
          "trap 'echo hup >>\"$0.signals\"' HUP; (trap '' HUP; exec sleep 600) & "
          "echo $PPID $$ >\"$0.new\" && mv \"$0.new\" \"$0\"; while kill -0 $! 2>/dev/null; do wait; done")
        file))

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

#!tuna
(import (timers) (processes) (processes-test family) (prefix (processes running) running:))

(define spawn-wait running:spawn-wait)

(define kinds '("staying" "leaving" "ignoring" "terminal" "left-group"))

(define (ignore-output bytes end) (void))

(define (start-programs! folder)
  (define (file kind) (string-append folder "/" kind))
  (processes:start "sh" (processes-test/family:staying (file "staying")) ignore-output)
  (processes:start "sh" (processes-test/family:leaving (file "leaving") 600) ignore-output)
  (processes:start "sh" (processes-test/family:ignoring-hangup (file "ignoring")) ignore-output)
  (processes:start "sh" (processes-test/family:staying (file "terminal")) ignore-output (lambda (status) (void))
    (processes:options [terminal '(24 . 80)]))
  (processes:start "sh" (processes-test/family:leaving-group (file "left-group")) ignore-output)
  (for-each (lambda (kind) (processes-test/family:wait-for-pids (file kind))) kinds))

(define %own-pid (begin (load-shared-object #f) ((foreign-procedure "getpid" () int))))

(define %kill (foreign-procedure "kill" (int int) int))

(define (%ends-with? s suffix)
  (let ([n (string-length s)] [k (string-length suffix)])
    (and (fx>= n k) (string=? suffix (substring s (fx- n k) n)))))

(define (%process-lines)
  (let-values ([(status output errors) (processes:run "ps" '("-A" "-o" "pid=" "-o" "ppid=" "-o" "command="))])
    (let ([port (open-string-input-port (utf8->string output))])
      (let loop ([lines '()])
        (let ([line (get-line port)])
          (if (eof-object? line)
              (reverse lines)
              (let* ([fields (open-string-input-port line)] [pid (read fields)] [parent (read fields)])
                (loop (cons (list pid parent (get-string-all fields)) lines)))))))))

(define (kill-watcher!)
  (let ([watcher (exists (lambda (line)
                           (and (eqv? (cadr line) %own-pid) (string? (caddr line))
                                (%ends-with? (caddr line) "/watcher.sh")
                                (car line)))
                         (%process-lines))])
    (unless watcher (error 'quitting:kill-watcher! "no watcher found"))
    (%kill watcher 9)
    (let wait ([tries 3000])
      (when (and (processes-test/family:running? watcher) (fx> tries 0))
        (timers:sleep 0.01)
        (wait (fx- tries 1))))))

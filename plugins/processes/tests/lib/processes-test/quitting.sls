#!tuna
(import (timers) (processes) (processes-test family))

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

(define (%parent-and-command pid)
  (guard (c [(i/o-error? c) #f])
    (let ([stat (call-with-input-file (format "/proc/~a/stat" pid) get-line)]
          [command (call-with-port (open-file-input-port (format "/proc/~a/cmdline" pid)) get-bytevector-all)])
      (and (string? stat) (bytevector? command)
           (let ([fields (let find-end ([i (fx- (string-length stat) 1)])
                           (if (char=? (string-ref stat i) #\))
                               (open-input-string (substring stat (fx+ i 1) (string-length stat)))
                               (find-end (fx- i 1))))])
             (read fields)
             (cons (read fields) (utf8->string command)))))))

(define (%ends-with? s suffix)
  (let ([n (string-length s)] [k (string-length suffix)])
    (and (fx>= n k) (string=? suffix (substring s (fx- n k) n)))))

(define (kill-watcher!)
  (let ([watcher (find (lambda (pid)
                         (let ([found (%parent-and-command pid)])
                           (and found (eqv? (car found) %own-pid)
                                (%ends-with? (cdr found) "/watcher.sh\x0;"))))
                       (filter values (map string->number (directory-list "/proc"))))])
    (unless watcher (error 'quitting:kill-watcher! "no watcher found"))
    (%kill watcher 9)
    (let wait ([tries 3000])
      (when (and (processes-test/family:running? watcher) (fx> tries 0))
        (timers:sleep 0.01)
        (wait (fx- tries 1))))))

#!tuna
(import (processes) (timers) (test-runner) (only (plugins files) runtime-folder))

;; A held program belongs to the module that started it, so the files of
;; one test, each a Tuna of its own, start and find it through this one.
(define %self (current-owner))

(define-record-type (%recorder make-recorder recorder?)
  (sealed #t)
  (fields (mutable text) (mutable end) (mutable status) (mutable starts))
  (protocol (lambda (new) (lambda () (new "" #f #f '())))))

(define (text r) (%recorder-text r))
(define (end r) (%recorder-end r))
(define (status r) (%recorder-status r))
(define (starts r) (reverse (%recorder-starts r)))

(define (on-output r)
  (lambda (bytes end)
    (unless (eof-object? bytes)
      (%recorder-starts-set! r (cons (- end (bytevector-length bytes)) (%recorder-starts r)))
      (%recorder-text-set! r (string-append (%recorder-text r) (utf8->string bytes)))
      (%recorder-end-set! r end))))

(define (on-exit r) (lambda (status) (%recorder-status-set! r (list status))))

(define (start r command mode)
  (call-as-owner %self
    (lambda ()
      (processes:start (car command) (cdr command) (on-output r) (on-exit r)
        (processes:options [held mode])))))

(define (held) (call-as-owner %self processes:held))

(define reattach
  (case-lambda
    [(r id) (reattach r id 0)]
    [(r id from) (call-as-owner %self (lambda () (processes:reattach id (on-output r) (on-exit r) from)))]))

(define (wait-for r text)
  (test-runner:wait-until (lambda () (string=? (%recorder-text r) text))))

(define (wait-for-exit r)
  (test-runner:wait-until (lambda () (%recorder-status r)))
  (car (%recorder-status r)))

(define (keep! file datum)
  (call-with-output-file file (lambda (p) (write datum p)) 'replace))

(define (kept file) (call-with-input-file file read))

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

(define (parent pid) (string->number (%ps-field pid "ppid")))

(define (ended-within? pids seconds)
  (let wait ([tries (* seconds 100)])
    (cond
      [(not (exists running? pids)) #t]
      [(fx= tries 0) #f]
      [else (timers:sleep 0.01) (wait (fx- tries 1))])))

(define %kill (foreign-procedure "kill" (int int) int))

(define (kill! pid signal) (%kill pid signal))

(define (kill-self!) (%kill ((foreign-procedure "getpid" () int)) 9))

(define (socket-of id)
  (let ([root (string-append (runtime-folder) "/held")])
    (exists (lambda (key)
              (let ([path (string-append root "/" key "/" id)])
                (and (file-exists? path) path)))
            (if (file-directory? root) (directory-list root) '()))))

(define (wait-until-output r)
  (test-runner:wait-until (lambda () (> (string-length (%recorder-text r)) 0))))

(define (contains? text part)
  (let ([n (string-length text)] [k (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i k) n)
           (or (string=? part (substring text i (+ i k))) (loop (+ i 1)))))))

(define (remove-tree! path)
  (let-values ([(status out err) (processes:run "rm" (list "-rf" path))])
    status))

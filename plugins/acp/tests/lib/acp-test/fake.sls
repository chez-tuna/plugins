#!tuna
(import (processes) (json) (timers) (test-runner))

(define folder
  (case-lambda
    [() (folder (getenv "HOME"))]
    [(home) (string-append home "/acp-fake")]))

;; The stand-in agent is a Chez script, not a test file, so it sits in
;; lib/; a test reaches its plugin's files in the install's copy.
(define (command)
  (let ([tuna (car (command-line))])
    (list tuna "--script" (string-append (path-parent tuna) "/plugins/acp/tests/lib/fake-agent.ss")
          (string-append (path-parent tuna) "/libraries") (folder))))

(define (%lines file)
  (if (file-exists? file)
      (call-with-input-file file
        (lambda (p)
          (let loop ([lines '()])
            (let ([line (get-line p)])
              (if (eof-object? line) (reverse lines) (loop (cons line lines)))))))
      '()))

(define started
  (case-lambda
    [() (started (getenv "HOME"))]
    [(home) (map string->number (%lines (string-append (folder home) "/started")))]))

(define (%own pid name) (format "~a/~a/~a" (folder) pid name))

(define children
  (case-lambda
    [(pid) (children pid (getenv "HOME"))]
    [(pid home)
     (map (lambda (line)
            (let ([space (let loop ([i 0]) (if (char=? (string-ref line i) #\space) i (loop (+ i 1))))])
              (cons (substring line 0 space) (string->number (substring line (+ space 1) (string-length line))))))
          (%lines (format "~a/~a/children" (folder home) pid)))]))

(define (received pid) (map string->json (%lines (%own pid "received"))))

(define (%ref object key)
  (let ([pair (and (pair? object) (assoc key object))]) (and pair (cdr pair))))

(define (received-methods pid)
  (filter values (map (lambda (m) (%ref m "method")) (received pid))))

(define (answers pid) (%lines (%own pid "answers")))

(define (open-gate! name)
  (call-with-output-file (string-append (folder) "/gates/" name) (lambda (p) (void)) 'replace))

(define (history session-id)
  (map string->json (%lines (string-append (folder) "/sessions/" session-id ".jsonl"))))

;; A zombie keeps its /proc entry until its parent reaps it.
(define (running? pid)
  (let ([line (guard (c [(i/o-error? c) #f])
                (call-with-input-file (format "/proc/~a/stat" pid) get-line))])
    (and (string? line)
         (let find-end ([i (fx- (string-length line) 1)])
           (if (char=? (string-ref line i) #\))
               (not (memv (string-ref line (fx+ i 2)) '(#\Z #\X)))
               (find-end (fx- i 1)))))))

(define (kill! pid)
  (processes:run "kill" (list "-KILL" (number->string pid))))

(define (ended-within? pids seconds)
  (let ([from (real-time)])
    (test-runner:wait-until (lambda () (not (exists running? pids))))
    (<= (- (real-time) from) (* seconds 1000))))

(define (user-message-ids session-id)
  (map (lambda (update) (%ref update "messageId"))
       (filter (lambda (update) (equal? "user_message_chunk" (%ref update "sessionUpdate"))) (history session-id))))

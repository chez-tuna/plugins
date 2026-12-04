#!tuna
(import (processes) (json) (timers) (test-runner))

(define folder
  (case-lambda
    [() (folder (getenv "HOME"))]
    [(home) (string-append home "/acp-fake")]))

;; The stand-in agent is a Chez script, not a test file, so it sits in
;; lib/, found beside this module; it finds its libraries where this Tuna
;; does.
(define (command)
  (list (car (command-line)) "--script" (string-append (path-parent (path-parent (module-file '(acp-test fake)))) "/fake-agent.ss")
        (test-runner:roots-file) (folder)))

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

(define (kill! pid)
  (processes:run "kill" (list "-KILL" (number->string pid))))

(define (ended-within? pids seconds)
  (let ([from (real-time)])
    (test-runner:wait-until (lambda () (not (exists running? pids))))
    (<= (- (real-time) from) (* seconds 1000))))

(define (user-message-ids session-id)
  (map (lambda (update) (%ref update "messageId"))
       (filter (lambda (update) (equal? "user_message_chunk" (%ref update "sessionUpdate"))) (history session-id))))

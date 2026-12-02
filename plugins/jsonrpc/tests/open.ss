(import (tuna) (test) (test-runner) (timers) (buffers) (json) (json-rpc) (jsonrpc) (jsonrpc-test servers))

(define (stream-connection name handlers . events)
  (let* ([sent '()] [closed 0]
         [c (apply jsonrpc:open name
              (lambda (bytes) (set! sent (cons bytes sent)))
              (lambda () (set! closed (+ closed 1)))
              handlers (jsonrpc:framing lines) events)])
    (values c (lambda () (map (lambda (bytes) (bytevector->json bytes)) (reverse sent))) (lambda () closed))))

(define (line json) (bytevector-append (json->bytevector json) (bytevector 10)))

(define (bytevector-append . parts)
  (let ([out (make-bytevector (apply + (map bytevector-length parts)))])
    (let loop ([parts parts] [at 0])
      (if (null? parts)
          out
          (begin
            (bytevector-copy! (car parts) 0 out at (bytevector-length (car parts)))
            (loop (cdr parts) (+ at (bytevector-length (car parts)))))))))

(define (bytevector-copy-range bytes start end)
  (let ([out (make-bytevector (- end start))])
    (bytevector-copy! bytes start out 0 (- end start))
    out))

(define (ref object key) (cdr (assoc key object)))

(test "jsonrpc:open sends through its send procedure, and a request takes the answer handed to jsonrpc:receive!"
  (let-values ([(c sent closed) (stream-connection "stream" (jsonrpc:handlers))])
    (let ([t (spawn-task (lambda (restore) (jsonrpc:request c "echo" '(("a" . 1)))))])
      (test-runner:wait-until (lambda () (pair? (sent))))
      (check-equal? '((("jsonrpc" . "2.0") ("id" . 1) ("method" . "echo") ("params" ("a" . 1)))) (sent))
      (jsonrpc:receive! c (line '(("jsonrpc" . "2.0") ("id" . 1) ("result" . "back"))))
      (check-equal? "back" (test-runner:join t)))
    (check (jsonrpc:running? c))
    (check-raises assertion-violation? (jsonrpc:connection-process c))))

(test "a message split across pieces handed to jsonrpc:receive! is read whole"
  (let-values ([(c sent closed) (stream-connection "pieces" (jsonrpc:handlers))])
    (let ([t (spawn-task (lambda (restore) (jsonrpc:request c "echo" '())))]
          [whole (line '(("jsonrpc" . "2.0") ("id" . 1) ("result" . 7)))])
      (test-runner:wait-until (lambda () (pair? (sent))))
      (jsonrpc:receive! c (bytevector-copy-range whole 0 10))
      (jsonrpc:receive! c (bytevector-copy-range whole 10 (bytevector-length whole)))
      (check-equal? 7 (test-runner:join t)))))

(test "jsonrpc:ended! fails the requests waiting with jsonrpc:&ended and runs the exit clause; jsonrpc:stop! calls close"
  (let*-values ([(exited) #f]
                [(c sent closed) (stream-connection "ending" (jsonrpc:handlers [exit (lambda (c status) (set! exited status))]))])
    (jsonrpc:stop! c)
    (check-equal? 1 (closed))
    (let ([t (spawn-task (lambda (restore) (jsonrpc-test/servers:raised (lambda () (jsonrpc:request c "wait" '())))))])
      (test-runner:wait-until (lambda () (pair? (sent))))
      (jsonrpc:ended! c 'closed)
      (check-equal? '(ended closed) (test-runner:join t)))
    (check-equal? 'closed exited)
    (check (not (jsonrpc:running? c)))
    (jsonrpc:ended! c 'again)
    (check-equal? 'closed exited)))

(test "the task answering a request knows its id through jsonrpc:answering-id, and nothing else does"
  (let*-values ([(seen) #f]
                [(c sent closed)
                 (stream-connection "answering"
                   (jsonrpc:handlers [request (lambda (c method params) (set! seen (jsonrpc:answering-id)) "done")]))])
    (check-equal? #f (jsonrpc:answering-id))
    (jsonrpc:receive! c (line '(("jsonrpc" . "2.0") ("id" . "first") ("method" . "work"))))
    (test-runner:wait-until (lambda () (pair? (sent))))
    (check-equal? "first" seen)
    (check-equal? '((("jsonrpc" . "2.0") ("id" . "first") ("result" . "done"))) (sent))))

(test "jsonrpc:cancel-answer! cancels the task answering a request, which answers -32800; an id no task answers is ignored"
  (let*-values ([(started unwound) (values #f #f)]
                [(c sent closed)
                 (stream-connection "cancelling"
                   (jsonrpc:handlers
                     [request (lambda (c method params)
                                (set! started #t)
                                (guard (e [#t (set! unwound #t) (raise e)])
                                  (timers:sleep 30)
                                  "late"))]))])
    (jsonrpc:receive! c (line '(("jsonrpc" . "2.0") ("id" . 5) ("method" . "slow"))))
    (test-runner:wait-until (lambda () started))
    (jsonrpc:cancel-answer! c 99)
    (jsonrpc:cancel-answer! c 5)
    (test-runner:wait-until (lambda () (pair? (sent))))
    (check unwound)
    (let ([answer (car (sent))])
      (check-equal? 5 (ref answer "id"))
      (check-equal? -32800 (ref (ref answer "error") "code")))))

(test "a task answering a request that is cancelled otherwise answers nothing"
  (let*-values ([(answering) #f]
                [(c sent closed)
                 (stream-connection "plain-cancel"
                   (jsonrpc:handlers [request (lambda (c method params) (set! answering (current-task)) (timers:sleep 30))]))])
    (jsonrpc:receive! c (line '(("jsonrpc" . "2.0") ("id" . 1) ("method" . "slow"))))
    (test-runner:wait-until (lambda () answering))
    (cancel-task answering)
    (test-runner:wait-until (lambda () (eq? (task-state answering) 'done)))
    (test-runner:wait-for-batch)
    (check-equal? '() (sent))))

(test "connections given one events log share its buffer, and each line names its connection"
  (let ([log (jsonrpc:make-events-log "shared")])
    (let-values ([(one sent-one closed-one) (stream-connection "one" (jsonrpc:handlers) log)]
                 [(two sent-two closed-two) (stream-connection "two" (jsonrpc:handlers) log)])
      (check (jsonrpc:events-log? log))
      (check (not (jsonrpc:events-log? one)))
      (jsonrpc:notify one "hello" 'null)
      (jsonrpc:notify two "hello" 'null)
      (check-equal? (jsonrpc:events-buffer one) (jsonrpc:events-buffer two))
      (check-equal? (jsonrpc:events-buffer log) (jsonrpc:events-buffer one))
      (check-equal? "*shared events*" (buffers:name (jsonrpc:events-buffer log)))
      (check-equal? '("one --> {\"jsonrpc\":\"2.0\",\"method\":\"hello\"}" "two --> {\"jsonrpc\":\"2.0\",\"method\":\"hello\"}")
        (jsonrpc-test/servers:log-lines one)))))

(test "jsonrpc:open refuses what is not a procedure, a framing or an events log"
  (check-raises assertion-violation? (jsonrpc:open "x" 'send void (jsonrpc:handlers)))
  (check-raises assertion-violation? (jsonrpc:open "x" void 'close (jsonrpc:handlers)))
  (check-raises assertion-violation? (jsonrpc:open "x" void void (jsonrpc:handlers) 'line))
  (check-raises assertion-violation? (jsonrpc:open "x" void void (jsonrpc:handlers) (jsonrpc:framing lines) 'log))
  (check-raises assertion-violation? (jsonrpc:receive! 'c (bytevector 1))))

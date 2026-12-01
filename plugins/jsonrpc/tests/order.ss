(import (tuna) (test) (test-runner) (jsonrpc) (json-rpc) (jsonrpc-test servers))

(define notified '())

(define-values (c record)
  (jsonrpc-test/servers:start! "ordered"
    (jsonrpc:handlers [notification (lambda (c method params) (set! notified (cons method notified)))])
    (jsonrpc:framing lines)))

(define after-answer '(("methods" . #("after-1" "after-2"))))

(test "a task waiting in jsonrpc:request takes its answer before the notifications the program wrote after it"
  (set! notified '())
  (let ([t (spawn-task (lambda (restore)
                         (let ([answer (jsonrpc:request c "answer-then-notify" after-answer)])
                           (list answer notified))))])
    (check-equal? '("answered" ()) (test-runner:join t))
    (test-runner:wait-until (lambda () (= 2 (length notified))))
    (check-equal? '("after-1" "after-2") (reverse notified))))

(test "a task waiting in jsonrpc:request takes an error answer before the notifications the program wrote after it"
  (set! notified '())
  (let ([t (spawn-task (lambda (restore)
                         (guard (e [(json-rpc-error? e) (list (condition-message e) notified)])
                           (jsonrpc:request c "fail-then-notify" after-answer))))])
    (check-equal? '("refused" ()) (test-runner:join t))
    (test-runner:wait-until (lambda () (= 2 (length notified))))))

(test "jsonrpc:request-async calls on-result before the notifications the program wrote after the answer"
  (set! notified '())
  (let ([seen #f])
    (jsonrpc:request-async c "answer-then-notify" after-answer
      (lambda (result) (set! seen (list result notified)))
      (lambda (e) (set! seen e)))
    (test-runner:wait-until (lambda () (= 2 (length notified))))
    (check-equal? '("answered" ()) seen)))

(test "jsonrpc:request-async calls on-error before the notifications the program wrote after the answer"
  (set! notified '())
  (let ([seen #f])
    (jsonrpc:request-async c "fail-then-notify" after-answer
      (lambda (result) (set! seen result))
      (lambda (e) (set! seen (list (condition-message e) notified))))
    (test-runner:wait-until (lambda () (= 2 (length notified))))
    (check-equal? '("refused" ()) seen)))

(test "jsonrpc:request-async on a connection that has ended calls on-error after it returns"
  (let ([ended (jsonrpc-test/servers:start "ended" (jsonrpc:handlers))] [seen '()] [p #f])
    (jsonrpc:stop! ended)
    (test-runner:wait-until (lambda () (not (jsonrpc:running? ended))))
    (set! p (jsonrpc:request-async ended "echo" '() (lambda (v) (set! seen v)) (lambda (e) (set! seen (list 'ended (jsonrpc:pending? p))))))
    (test-runner:wait-until (lambda () (pair? seen)))
    (check-equal? '(ended #t) seen)))

(define-values (asking asking-record)
  (jsonrpc-test/servers:start! "asking"
    (jsonrpc:handlers
      [request (lambda (c method params) (list->vector notified))]
      [notification (lambda (c method params) (set! notified (cons method notified)))])
    (jsonrpc:framing lines)))

(test "the task a request from the program runs in has its turn before the notifications the program wrote after the request"
  (set! notified '())
  (check-equal? '#() (jsonrpc:request asking "ask-then-notify" after-answer))
  (test-runner:wait-until (lambda () (= 2 (length notified)))))

(test "jsonrpc:request-async's procedures run in a task, so they may pause, and still before the notifications written after the answer"
  (set! notified '())
  (let ([seen #f])
    (jsonrpc:request-async c "answer-then-notify" after-answer
      (lambda (result)
        (let ([before notified])
          (join-task (spawn-task (lambda (restore) (void))))
          (set! seen (list result before))))
      (lambda (e) (set! seen e)))
    (test-runner:wait-until (lambda () (and seen (= 2 (length notified)))))
    (check-equal? '("answered" ()) seen)))

(test "when the program ends, its exit clause runs before jsonrpc:request-async's on-error gets jsonrpc:&ended"
  (let* ([events '()]
         [ending (jsonrpc-test/servers:start "ending"
                   (jsonrpc:handlers [exit (lambda (c status) (set! events (cons 'exit events)))])
                   (jsonrpc:framing lines))])
    (jsonrpc:request-async ending "wait" '() (lambda (v) (void)) (lambda (e) (set! events (cons 'ended events))))
    (jsonrpc:request-async ending "exit" '(("status" . 0)) (lambda (v) (void)) (lambda (e) (void)))
    (test-runner:wait-until (lambda () (= 2 (length events))))
    (check-equal? '(exit ended) (reverse events))))

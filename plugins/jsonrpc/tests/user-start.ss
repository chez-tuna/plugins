(import (tuna) (test) (test-runner) (timers) (options) (processes) (jsonrpc) (jsonrpc-test servers) (jsonrpc-test follower))

(define (violation thunk)
  (guard (c [(assertion-violation? c) (list (condition-who c) (condition-message c))])
    (thunk)
    'no-violation))

(define (ignore-output bytes end) (void))

(test "jsonrpc:start-for-user starts a user process whose output is held while nobody follows; the connection's id is its process's, and the starting module's handlers get its messages"
  (options:set! processes:log-size 1000)
  (let* ([c (car (jsonrpc-test/follower:start!))] [process (jsonrpc:connection-process c)]
         [own (jsonrpc-test/follower:start-own!)])
    (check (jsonrpc:user-connection? c))
    (check (not (jsonrpc:user-connection? own)))
    (check (not (jsonrpc:user-connection? 'c)))
    (check (memq process (processes:all)))
    (check-equal? #f (processes:owner process))
    (check-equal? (processes:id process) (jsonrpc:connection-id c))
    (check-equal? "sent" (jsonrpc:request c "notify" '(("methods" . #("A")))))
    (check (member '(notification "A") (jsonrpc-test/follower:noted)))
    (unload-owner! (module-owner '(jsonrpc-test follower)))
    (let ([mark (processes:output-end process)])
      (jsonrpc:request-async c "big" '(("size" . 5000)) (lambda (v) (void)) (lambda (e) (void)))
      (test-runner:wait-until (lambda () (>= (processes:output-end process) (+ mark 1000))))
      (timers:sleep 0.2)
      (check (< (processes:output-end process) (+ mark 5000)))
      (check-equal? #f (processes:status process))
      (check-equal? mark (processes:attach! process mark ignore-output)))
    (options:unset! processes:log-size)
    (jsonrpc:stop! c)
    (check-equal? '(jsonrpc:connection-id "not a user connection") (violation (lambda () (jsonrpc:connection-id own))))
    (check-equal? '(jsonrpc:output-end "not a user connection") (violation (lambda () (jsonrpc:output-end own))))))

(load-module! '(jsonrpc-test follower))

(test "jsonrpc:stop! from any module stops a user connection's program as processes:stop! does, and its follower's exit clause gets the status"
  (let ([c (car (jsonrpc-test/follower:start!))])
    (check-equal? "sent" (jsonrpc:request c "notify" '(("methods" . #("A")))))
    (jsonrpc:stop! c)
    (test-runner:wait-until (lambda () (member '(exit -1) (jsonrpc-test/follower:noted))))
    (check-equal? -1 (processes:status (jsonrpc:connection-process c)))
    (check (not (jsonrpc:running? c)))
    (check-equal? #f (jsonrpc:find (jsonrpc:connection-id c)))))

(test "jsonrpc:start-for-user checks its arguments as jsonrpc:start does"
  (let-values ([(command record) (jsonrpc-test/servers:fake-server (jsonrpc:framing lines))])
    (check-equal? '(jsonrpc:start-for-user "not a list of a program and its arguments")
      (violation (lambda () (jsonrpc:start-for-user "agent" '() (jsonrpc:handlers)))))
    (check-equal? '(jsonrpc:start-for-user "a connection keeps standard error apart itself")
      (violation (lambda () (jsonrpc:start-for-user "agent" command (jsonrpc:handlers) (processes:options [separate-stderr #t])))))
    (check-equal? '(jsonrpc:find "not a string") (violation (lambda () (jsonrpc:find 'id))))))

(test "a user process's standard error is kept apart and logged once the program has ended"
  (let ([c (car (jsonrpc-test/follower:start!))])
    (check-equal? "written" (jsonrpc:request c "stderr" '(("text" . "warning: one\nwarning: two\n"))))
    (jsonrpc:request-async c "exit" '(("status" . 0)) (lambda (v) (void)) (lambda (e) (void)))
    (test-runner:wait-until (lambda () (member '(exit 0) (jsonrpc-test/follower:noted))))
    (check-equal? '("stderr: warning: one" "stderr: warning: two")
      (filter (lambda (line) (and (> (string-length line) 8) (string=? "stderr: " (substring line 0 8))))
              (jsonrpc-test/servers:log-lines c)))))

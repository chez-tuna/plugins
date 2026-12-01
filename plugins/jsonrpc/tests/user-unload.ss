(import (tuna) (test) (test-runner) (timers) (plugins) (processes) (jsonrpc) (jsonrpc-test servers) (jsonrpc-test follower))

(define (as-command thunk) (call-as-owner (plugins:repl-owner) thunk))

(define (ended-with thunk)
  (guard (c [(jsonrpc:ended? c) (list 'ended (jsonrpc:ended-status c) (condition-message c))])
    (thunk)))

(define (contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n) (or (string=? part (substring s i (+ i m))) (loop (+ i 1)))))))

(define (how-ended task) (let-values ([(how detail) (join-task task)]) how))

(test "a C-g on a task waiting for an answer on a user connection calls the follower's cancel clause"
  (let* ([started (jsonrpc-test/follower:start!)] [c (car started)] [record (cadr started)]
         [waiting (as-command (lambda () (spawn-task (lambda (restore) (jsonrpc:request c "wait" '())))))])
    (jsonrpc-test/servers:wait-for-records record 1)
    (cancel-task waiting)
    (check-equal? 'cancelled (how-ended waiting))
    (check-equal? '((cancel 1)) (jsonrpc-test/follower:noted))
    (jsonrpc-test/servers:wait-for-records record 2)
    (check (contains? (cadr (jsonrpc-test/servers:record-of record)) "$/cancelRequest"))
    (jsonrpc:stop! c)))

(define agent (jsonrpc-test/follower:start!))

(define c (car agent))

(test "the follower's reload sends the program nothing: its own task waiting in jsonrpc:request is quit, a command's jsonrpc:request-async is dropped, a (repl) task waiting in jsonrpc:request raises jsonrpc:&ended, a request task it quits answers nothing, and the program runs on"
  (let* ([record (cadr agent)]
         [own (jsonrpc-test/follower:start-own!)]
         [called '()] [note! (lambda (x) (set! called (cons x called)))]
         [r1 (jsonrpc-test/follower:request-in-task c "wait" '())])
    (jsonrpc-test/servers:wait-for-records record 1)
    (as-command (lambda () (jsonrpc:request-async c "wait" '() note! note!)))
    (let ([r3 (as-command (lambda () (spawn-task (lambda (restore) (ended-with (lambda () (jsonrpc:request c "wait" '())))))))])
      (jsonrpc-test/servers:wait-for-records record 3)
      (jsonrpc:request-async c "ask" '(("method" . "hold")) note! note!)
      (jsonrpc-test/servers:wait-for-records record 4)
      (test-runner:wait-until (lambda () (member '(request "hold" #f) (jsonrpc-test/follower:noted))))
      (reload-modules! '((jsonrpc-test follower)))
      (test-runner:wait-until (lambda () (eq? (task-state r3) 'done)))
      (check-equal? '(ended #f "the following module unloaded") (test-runner:join r3))
      (check-equal? 'stopped (how-ended r1))
      (timers:sleep 0.3)
      (check-equal? '() called)
      (check-equal? 4 (length (jsonrpc-test/servers:record-of record)))
      (check (not (exists (lambda (line) (contains? line "$/cancelRequest")) (jsonrpc-test/servers:record-of record))))
      (check-equal? #f (processes:status (jsonrpc:connection-process c)))
      (check (jsonrpc:running? c))
      (test-runner:wait-until (lambda () (processes:status (jsonrpc:connection-process own))))
      (check (not (jsonrpc:running? own))))))

(test "the reloaded follower finds the same connection by its id"
  (check (eq? c (jsonrpc:find (jsonrpc:connection-id c))))
  (check-equal? #f (jsonrpc:find "1763367298-41822-4")))

(test "the program's answers to the requests waiting at the reload reach the next follower's orphan clause, whichever task sent each"
  (let ([from (jsonrpc:output-end c)] [released #f])
    (jsonrpc:request-async c "release" '() (lambda (v) (set! released v)) (lambda (e) (set! released e)))
    (jsonrpc-test/follower:follow! c from)
    (test-runner:wait-until (lambda () released))
    (check-equal? "released" released)
    (check-equal? '((orphan 1 (result (("released" . 1)))) (orphan 2 (result (("released" . 2)))) (orphan 3 (result (("released" . 3)))))
      (jsonrpc-test/follower:noted))))

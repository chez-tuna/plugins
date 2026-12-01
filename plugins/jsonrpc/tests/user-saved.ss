(import (tuna) (test) (test-runner) (plugins) (processes) (jsonrpc) (jsonrpc-test servers) (jsonrpc-test follower))

(define (starts? prefix line)
  (and (>= (string-length line) (string-length prefix)) (string=? prefix (substring line 0 (string-length prefix)))))

(define (count-of line lines) (length (filter (lambda (l) (string=? l line)) lines)))

(define first-agent (jsonrpc-test/follower:start!))

(define second-agent (jsonrpc-test/follower:start!))

(define first-id (jsonrpc:connection-id (car first-agent)))

(define second-id (jsonrpc:connection-id (car second-agent)))

(define (saved-ids) (eval-in-module '(map (lambda (entry) (vector-ref entry 1)) (%user-connections)) '(jsonrpc)))

(test "jsonrpc reloaded finds its user connections still running, with their next request ids and events logs, and the modules that follow them reload and follow again"
  (let* ([a (car first-agent)] [b (car second-agent)] [log (jsonrpc:events-buffer a)])
    (check-equal? "sent" (jsonrpc:request a "notify" '(("methods" . #("A")))))
    (check-equal? '#(1) (jsonrpc:request b "echo" '#(1)))
    (check-equal? '#(2) (jsonrpc:request b "echo" '#(2)))
    (let ([from-a (jsonrpc:output-end a)] [from-b (jsonrpc:output-end b)])
      (reload-modules! '((jsonrpc)))
      (check (member '(jsonrpc-test follower) (loaded-modules)))
      (let ([a (jsonrpc:find first-id)] [b (jsonrpc:find second-id)])
        (check (jsonrpc:user-connection? a))
        (check (jsonrpc:user-connection? b))
        (check-equal? (list from-a from-b) (map jsonrpc:output-end (list a b)))
        (check-equal? 0 (jsonrpc-test/follower:follow! a 0))
        (check-equal? from-b (jsonrpc-test/follower:follow! b from-b))
        (check-equal? '#(3) (jsonrpc:request b "echo" '#(3)))
        (check (starts? "{\"jsonrpc\":\"2.0\",\"id\":3," (list-ref (jsonrpc-test/servers:record-of (cadr second-agent)) 2)))
        (check-equal? "sent" (jsonrpc:request a "notify" '(("methods" . #("B")))))
        (check-equal? '((notification "A") (orphan 1 (result "sent")) (notification "B")) (jsonrpc-test/follower:noted))
        (check (eq? log (jsonrpc:events-buffer a)))
        (check-equal? 1 (count-of "<-- {\"jsonrpc\":\"2.0\",\"method\":\"A\",\"params\":{\"n\":1}}" (jsonrpc-test/servers:log-lines a)))))))

(test "with jsonrpc turned off its user connections' programs run on, unfollowed, and turned on again it finds them"
  (let ([processes (map (lambda (id) (jsonrpc:connection-process (jsonrpc:find id))) (list first-id second-id))])
    (unload-owner! (module-owner '(jsonrpc)))
    (check (not (member '(jsonrpc-test follower) (loaded-modules))))
    (check-equal? '(#f #f) (map processes:status processes))
    (load-module! '(jsonrpc))
    (load-module! '(jsonrpc-test follower))
    (let ([b (jsonrpc:find second-id)])
      (check (eq? (cadr processes) (jsonrpc:connection-process b)))
      (jsonrpc-test/follower:follow! b (jsonrpc:output-end b))
      (check-equal? '#(4) (jsonrpc:request b "echo" '#(4))))))

(test "a saved connection whose program has ended, as after a restart, is dropped when jsonrpc loads"
  (let* ([a (jsonrpc:find first-id)] [process (jsonrpc:connection-process a)])
    (unload-owner! (module-owner '(jsonrpc-test follower)))
    (jsonrpc:stop! a)
    (test-runner:wait-until (lambda () (processes:status process)))
    (jsonrpc:stop! a)
    (check-equal? #f (processes:find first-id))
    (check-equal? (list first-id second-id) (list-sort string<? (saved-ids)))
    (unload-owner! (module-owner '(jsonrpc)))
    (load-module! '(jsonrpc))
    (check-equal? #f (jsonrpc:find first-id))
    (check (jsonrpc:find second-id))
    (check-equal? (list second-id) (saved-ids))))

(test "a task waiting on a user connection that nobody follows raises jsonrpc:&ended when jsonrpc reloads"
  (let* ([b (jsonrpc:find second-id)]
         [waiting (call-as-owner (plugins:repl-owner)
                    (lambda ()
                      (spawn-task
                        (lambda (restore)
                          (guard (c [(jsonrpc:ended? c) (list 'ended (jsonrpc:ended-status c) (condition-message c))])
                            (jsonrpc:request b "wait" '() #f))))))])
    (test-runner:wait-until (lambda () (eq? (task-state waiting) 'paused)))
    (reload-modules! '((jsonrpc)))
    (test-runner:wait-until (lambda () (eq? (task-state waiting) 'done)))
    (check-equal? '(ended #f "jsonrpc unloaded") (test-runner:join waiting))
    (check (jsonrpc:find second-id))))

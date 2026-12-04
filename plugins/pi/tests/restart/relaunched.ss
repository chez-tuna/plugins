(import (test) (test-runner) (processes) (pi) (test-pi) (pi-test))

(test "a saved chat whose Pi's holder is gone is started again on its session, with the configured command"
  (test-runner:wait-until (lambda () (pair? (pi:chats))))
  (let ([chat (car (pi:chats))])
    (pi-test:idle chat)
    (check-equal? '(1 "kept-session") (list (length (pi:chats)) (pi:chat-session-id chat)))
    (check-equal? '() (pi:chat-dialogs chat))
    (check-equal? '("--from-init" "--mode" "rpc" "--session-id" "kept-session") (test-pi:arguments (pi-test:fake chat)))
    (pi:stop! chat)))

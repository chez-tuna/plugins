(import (tuna) (test) (test-user) (test-runner) (keys) (chat) (acp) (acp-chat) (acp-test) (acp-test fake) (chat-test) (acp-chat-test))

(define s (acp-chat-test:shown (getenv "HOME")))

(define (exited!)
  (acp:send! s "(exit 1 \"first line\\nlast line\\n\")")
  (test-runner:wait-until (lambda () (eq? 'exited (acp:session-activity s))))
  (test-user:settle))

(define (last-notices n)
  (let ([all (acp-chat-test:notices)]) (list-tail all (- (length all) n))))

(test "when the agent exits, the chat says so with the end of its error output, under a button that restarts it"
  (acp-test:turn! s "(say \"m1\" \"Before\")")
  (exited!)
  (check-equal? '(("error" "Fake exited with status 1.first linelast line") ("error" "Restart Fake")) (last-notices 2))
  (check-equal? "Fake · Default · Manual · exited" (acp-chat-test:status)))

(test "RET in an exited chat is refused, saying how to restart, and the text stays"
  (acp-chat-test:to-prompt! s)
  (test-user:type! "hello")
  (test-user:press! "RET")
  (test-user:settle)
  (check (member '("warning" "Fake has exited; restart with C-c C-x") (acp-chat-test:notices)))
  (check-equal? "hello" (chat-test:prompt-text s))
  (keys:unbind! chat:keymap "C-c C-x")
  (test-user:press! "RET")
  (test-user:settle)
  (check (member '("warning" "Fake has exited; restart with M-x chat:restart") (acp-chat-test:notices)))
  (keys:bind! chat:keymap "C-c C-x" chat:restart)
  (check-equal? "hello" (chat-test:prompt-text s)))

(test "the button restarts the agent and loads the session, with one child for it; the prompt keeps its text"
  (test-user:click-element! (car (acp-chat-test:elements "ui-button")))
  (acp-test:idle s)
  (test-user:settle)
  (check-equal? 1 (length (acp-test:child-pids s)))
  (check-equal? "hello" (chat-test:prompt-text s))
  (check-equal? '() (acp-chat-test:elements "ui-button"))
  (check-equal? '("Before") (acp-chat-test:texts "chat-reply")))

(test "C-c C-x is refused while the agent runs, and restarts it once it has exited"
  (acp-chat-test:to-prompt! s)
  (check-equal? '("Fake is running") (chat-test:press! "C-c C-x"))
  (exited!)
  (test-user:press! "C-c C-x")
  (acp-test:idle s)
  (test-user:settle)
  (check-equal? '("Before") (acp-chat-test:texts "chat-reply"))
  (check-equal? "hello" (chat-test:prompt-text s)))

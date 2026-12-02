(import (tuna) (test) (test-user) (test-runner) (tables) (buffers) (views) (layout) (files) (echo-area) (minibuffer) (chat)
        (acp) (acp-chat) (acp-test) (acp-test fake) (chat-test) (acp-chat-test))

(define home (getenv "HOME"))

(define s (acp-chat-test:shown home))

(define (send! text)
  (acp-chat-test:to-prompt! s)
  (test-user:type! text)
  (test-user:press! "RET"))

(define (idle)
  (acp-test:idle (chat-test:current))
  (test-user:settle))

(define (cycled! said)
  (test-user:press! "C-c C-a")
  (test-runner:wait-until (lambda () (equal? said (echo-area:current-message)))))

(test "C-c C-a sets the agent's next mode, after the last the first, and says which"
  (cycled! "Session mode: Plan")
  (check-equal? "plan" (acp:mode-id (acp:session-mode s)))
  (cycled! "Session mode: Auto")
  (cycled! "Session mode: Manual")
  (check-equal? "default" (acp:mode-id (acp:session-mode s))))

(test "a mode the agent changes on its own shows in the status"
  (send! "(mode \"plan\")")
  (idle)
  (check-equal? "Fake · Default · Plan · idle" (acp-chat-test:status)))

(test "an agent whose config-options name a model starts its sessions with it"
  (tables:set! acp:agents 'fast (acp:agent "Fast" (acp-test/fake:command) [config-options '(("model" . "haiku"))]))
  (let ([fast (acp:start 'fast home)])
    (acp-test:idle fast)
    (chat:show! fast)
    (test-user:settle)
    (check-equal? "Fast · Haiku 5.5 · Manual · idle" (acp-chat-test:status))
    (acp:close! fast)
    (chat:show! s)))

(test "acp-chat:show-events shows the agent's events log in another view, the chat kept selected"
  (chat-test:run! acp-chat:show-events)
  (check (eq? (chat:buffer s) (views:buffer (chat-test:view))))
  (check (exists (lambda (v) (equal? "*Fake events*" (buffers:name (views:buffer v)))) (layout:views)))
  (layout:reset-layout)
  (chat:show! s))

(test "f on your message goes on in a new chat on a copy of the session before that message, the message in its prompt, asking nothing; the old chat stays"
  (send! "(say \"f1\" \"One\")")
  (idle)
  (send! "(say \"f2\" \"Two\")")
  (idle)
  (acp-chat-test:at-last! s "(say \"f2\"")
  (test-user:press! "f")
  (test-runner:wait-until (lambda () (not (eq? s (chat-test:current)))))
  (let ([copy (chat-test:current)])
    (check-equal? "(say \"f2\" \"Two\")" (chat-test:prompt-text copy))
    (check-equal? '("One") (acp-chat-test:texts "chat-reply"))
    (check (memq s (acp:sessions)))
    (check-equal? 1 (length (acp-chat-test:requests s "session/fork")))
    (buffers:kill! (chat:buffer copy))
    (chat:show! s)))

(test "f on the session's first message goes on in a new chat on a new session, the message in its prompt"
  (let ([first (car (filter acp:user-message? (acp:session-transcript s)))])
    (acp-chat-test:at-last! s (acp:user-message-text first))
    (test-user:press! "f")
    (test-runner:wait-until (lambda () (not (eq? s (chat-test:current)))))
    (let ([copy (chat-test:current)])
      (acp-test:idle copy)
      (check-equal? (acp:user-message-text first) (chat-test:prompt-text copy))
      (check-equal? '() (acp:session-transcript copy))
      (buffers:kill! (chat:buffer copy))
      (chat:show! s))))

(test "region of an unmodified file of the chat's folder goes to the prompt as its path and lines"
  (call-with-output-file (string-append home "/notes.txt") (lambda (p) (put-string p "a\nb\nc\nd\n")))
  (let ([b (files:visit (string-append home "/notes.txt"))])
    (layout:switch-to-buffer b)
    (views:set-point! (chat-test:view) (chat-test:position-of b "b" 0))
    (views:set-mark! (chat-test:view) (chat-test:position-of b "d" 0))
    (test-user:press! "C-c a r")
    (check (eq? (chat:buffer s) (views:buffer (chat-test:view))))
    (check-equal? "notes.txt:2-3" (chat-test:prompt-text s))
    (chat:set-prompt! s "")))

(test "C-c C-n asks while the agent works; then the session closes and a new one goes on in the same buffer, the prompt kept"
  (send! "(say \"n1\" \"Working\") (gate \"never\")")
  (test-runner:wait-until (lambda () (member '(reply "Working") (acp-test:transcript s))))
  (test-user:type! "kept")
  (test-user:press! "C-c C-n")
  (check-equal? "Fake is working; stop it and start a new session? (y or n) " (acp-chat-test:minibuffer-text))
  (test-user:press! "n")
  (check (memq s (acp:sessions)))
  (let ([b (chat:buffer s)] [closes (length (acp-chat-test:requests s "session/close"))])
    (test-user:press! "C-c C-n y")
    (test-runner:wait-until (lambda () (not (memq s (acp:sessions)))))
    (let ([new (chat-test:current)])
      (check (not (eq? s new)))
      (check (eq? b (chat:buffer new)))
      (check-equal? "kept" (chat-test:prompt-text new))
      (acp-test:idle new)
      (test-user:settle)
      (check-equal? (+ closes 1) (length (acp-chat-test:requests new "session/close")))
      (check-equal? '() (acp-chat-test:texts "chat-reply"))
      (set! s new)
      (chat:set-prompt! s ""))))

(test "acp-chat:stop asks while the agent works, then closes the session and kills its chat"
  (send! "(say \"n2\" \"Working\") (gate \"never\")")
  (test-runner:wait-until (lambda () (member '(reply "Working") (acp-test:transcript s))))
  (let ([b (chat:buffer s)])
    (spawn-task (lambda (restore) (views:call-with-view (chat-test:view) (lambda () (commands:run acp-chat:stop)))))
    (test-user:settle)
    (check-equal? "Fake is working; stop it and end the chat? (y or n) " (acp-chat-test:minibuffer-text))
    (test-user:press! "y")
    (test-runner:wait-until (lambda () (not (buffers:live? b))))
    (check (not (memq s (acp:sessions))))))

(test "killing a chat's buffer closes its session: its child ends within 3 s, and the agent's program stops once it holds no session"
  (let* ([one (acp-chat-test:shown home)] [two (acp-chat-test:shown home)] [pid (acp-test:agent-pid one)]
         [children (acp-test:child-pids one)])
    (buffers:kill! (chat:buffer one))
    (check (acp-test/fake:ended-within? children 3))
    (check (not (memq one (acp:sessions))))
    (check (acp-test/fake:running? pid))
    (buffers:kill! (chat:buffer two))
    (check (acp-test/fake:ended-within? (list pid) 3))))

(test "acp-chat's commands raise not in an agent chat outside one"
  (layout:switch-to-buffer (buffers:make "plain" ""))
  (check-equal? '("not in an agent chat") (chat-test:reports-during (lambda () (chat-test:run! acp-chat:new-session)))))

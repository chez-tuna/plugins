(import (tuna) (test) (test-user) (test-runner) (options) (tables) (buffers) (views) (layout) (files) (chat) (acp) (acp-chat)
        (acp-picker) (acp-test) (acp-test fake) (chat-test) (acp-chat-test) (acp-picker-test picking) (completion-test picking))

(define home (getenv "HOME"))

(call-with-output-file (string-append home "/notes.txt") (lambda (p) (put-string p "one\n")))

(acp-chat-test:define-agent! 'other "Other")

(layout:switch-to-buffer (files:visit (string-append home "/notes.txt")))

(test "acp-picker:start reads an agent by title, acp-chat:agent's first, each with its command, and shows a new chat with it in the selected view"
  (test-user:press! "C-c a s")
  (check-equal? '("Fake" "Claude" "Other") (acp-picker-test/picking:texts))
  (check-equal? (cons 'shadow "claude-agent-acp") (cadr (assoc "Claude" (acp-picker-test/picking:rows))))
  (check-equal? (cons 'shadow (apply string-append (car (acp-test/fake:command)) (map (lambda (part) (string-append " " part)) (cdr (acp-test/fake:command)))))
    (cadr (assoc "Other" (acp-picker-test/picking:rows))))
  (test-user:type! "Oth")
  (acp-picker-test/picking:settled)
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (pair? (acp:sessions))))
  (let ([s (car (acp:sessions))])
    (check-equal? (list 'other (string-append home "/")) (list (acp:session-agent s) (acp:session-directory s)))
    (check (eq? s (chat-test:current)))
    (acp-test:idle s)))

(test "a second start makes another chat, though one with the agent is open in the folder"
  (layout:switch-to-buffer (files:visit (string-append home "/notes.txt")))
  (test-user:press! "C-c a s")
  (acp-picker-test/picking:settled)
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (= 2 (length (acp:sessions)))))
  (check-equal? '(other fake) (map acp:session-agent (acp:sessions)))
  (check (eq? (cadr (acp:sessions)) (chat-test:current))))

(test "C-g reads no agent and starts nothing"
  (test-user:press! "C-c a s")
  (acp-picker-test/picking:settled)
  (check-equal? '() (completion-test/picking:quit!))
  (check-equal? 2 (length (acp:sessions))))

(test "acp-picker:start checks what code passes it"
  (check-equal? "not an agent of acp:agents" (chat-test:raised (lambda () (acp-picker:start 'nobody)))))

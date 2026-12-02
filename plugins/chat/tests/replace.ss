(import (tuna) (test) (test-user) (buffers) (views) (chat) (chat-test fake-talks) (chat-test fake-agents) (chat-test))

(define home (getenv "HOME"))

(define (drafts) (chat-test/fake-agents:echo-drafts))

(define first (chat-test/fake-talks:start 'echo home))

(chat:show! first)

(chat-test/fake-talks:reply! first "Old reply")

(test-user:type! "kept")

(test-user:settle)

(test "chat:replace! shows another conversation in a chat's buffer: its name, prompt and draft stay, and the conversation left ends without killing it"
  (let* ([b (chat:buffer first)] [name (buffers:name b)] [second (chat-test/fake-talks:start 'echo home)])
    (chat-test/fake-talks:reply! second "New reply")
    (chat:replace! first second)
    (test-user:settle)
    (check (eq? b (chat:buffer second)))
    (check (eq? second (chat:conversation-of b)))
    (check (eq? second (chat-test:current)))
    (check-equal? name (buffers:name b))
    (check-equal? "kept" (chat-test:prompt-text second))
    (check-equal? "New reply\nkept\n" (chat-test:shown second))
    (check-equal? (list (cons (chat-test/fake-talks:talk-session second) "kept")) (drafts))
    (chat-test/fake-talks:end! first)
    (test-user:settle)
    (check (buffers:live? b))
    (check (eq? b (views:buffer (chat-test:view))))))

(test "chat:replace! takes two conversations of one source, the second shown in no buffer"
  (let ([parrot (chat-test/fake-talks:start 'parrot home)] [shown (car ((chat-test/fake-talks:live 'echo)))])
    (check-equal? "not a conversation of the same source" (chat-test:raised (lambda () (chat:replace! shown parrot))))
    (let ([other (chat-test/fake-talks:start 'echo home)])
      (chat:buffer other)
      (check-equal? "already shown in a buffer" (chat-test:raised (lambda () (chat:replace! shown other))))
      (check-equal? "not shown in a buffer"
        (chat-test:raised (lambda () (chat:replace! (chat-test/fake-talks:start 'echo home) (chat-test/fake-talks:start 'echo home))))))))

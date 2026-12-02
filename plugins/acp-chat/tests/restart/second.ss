(import (test) (test-runner) (test-user) (buffers) (chat) (acp) (acp-chat) (acp-test) (chat-test) (acp-chat-test))

(test "the chat open at quit opens again on its session, its conversation drawn and its unsent prompt kept"
  (test-runner:wait-until (lambda () (pair? (acp:sessions))))
  (let ([s (car (acp:sessions))])
    (acp-test:idle s)
    (test-user:settle)
    (check-equal? (string-append "*fake: " (path-last (getenv "HOME")) "*") (buffers:name (chat:buffer s)))
    (check-equal? "unsent words" (chat-test:prompt-text s))
    (chat:show! s)
    (test-user:settle)
    (check-equal? '("Kept") (acp-chat-test:texts "chat-reply"))))

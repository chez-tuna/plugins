(import (test-user) (test-runner) (chat) (acp) (acp-test) (acp-test fake) (acp-chat-test))

(define s (acp-chat-test:shown (getenv "HOME")))

(acp-test:turn! s "(say \"m1\" \"Kept\")")

(test-user:type! "unsent words")

(acp:send! s "(gate \"never\")")

;; The quit must find the turn running and the draft saved, so the agent
;; has written the prompt to the session and a batch has ended before this
;; file ends.
(test-runner:wait-until (lambda () (= 3 (length (acp-test/fake:history (acp:session-id s))))))

(test-runner:wait-for-batch)

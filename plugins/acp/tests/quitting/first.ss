(import (test) (test-runner) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define s (acp-test:started (getenv "HOME")))

(acp-test:turn! s "(say \"m1\" \"Kept\")")

(acp:set-config-option! s (acp:session-model s) "haiku")

(acp:send! s "(gate \"never\")")

;; The quit must find the turn running, so the agent has written the prompt
;; to the session before this file ends.
(test-runner:wait-until
  (lambda () (= 3 (length (acp-test/fake:history (acp:session-id s))))))

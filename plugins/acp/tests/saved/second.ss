(import (test) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(test "a session closed before the restart is loaded with the configuration options set in it"
  (check-equal? '() (acp:sessions))
  (let ([s (acp:start 'fake (getenv "HOME") (call-with-input-file (string-append (getenv "HOME") "/closed-id") read))])
    (acp-test:idle s)
    (check-equal? "haiku" (acp:config-option-value (acp:session-model s)))
    (acp:close! s)))

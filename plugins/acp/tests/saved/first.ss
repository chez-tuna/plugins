(import (test) (acp) (acp-test))

(acp-test:use-fake!)

(define s (acp-test:started (getenv "HOME")))

(acp:set-config-option! s (acp:session-model s) "haiku")

(call-with-output-file (string-append (getenv "HOME") "/closed-id") (lambda (p) (write (acp:session-id s) p)))

(acp:close! s)

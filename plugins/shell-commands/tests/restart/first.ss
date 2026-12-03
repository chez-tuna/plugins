(import (tuna) (test-runner) (test-user) (buffers) (runs) (editing) (minibuffer) (command-picker) (shell-commands) (shell-commands-test))

(test-user:press! "M-!")
(test-user:type! "echo kept")
(test-user:press! "RET")
(test-user:press! "M-x")
(test-user:type! "shell-commands:compile")
(test-user:press! "RET C-a C-k")
(test-user:type! "echo built")
(test-user:press! "RET")
;; A run still going when this Tuna ends is reported by the next as ended
;; while it was away.
(test-runner:wait-until (lambda () (let ([b (buffers:find "*compilation*")]) (and b (runs:status b)))))

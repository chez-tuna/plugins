(import (tuna) (test-runner) (processes) (terminal) (terminal-test))

(define t (terminal:start #f))
(define sleeper (terminal:start '("sleep" "30")))
(terminal-test:wait-for t "$ ")
(terminal:send! t "cd /tmp; seq 1 30\r")
(terminal-test:wait-for t "\n30\n$ ")
(call-with-output-file "shell-pid" (lambda (p) (write (processes:pid (terminal:process t)) p)))
;; A held program's pid is known once its holder has started it, which
;; nothing above waited for.
(test-runner:wait-until (lambda () (processes:pid (terminal:process sleeper))))
(call-with-output-file "sleep-pid" (lambda (p) (write (processes:pid (terminal:process sleeper)) p)))
(terminal:send! t "sleep 1; seq 31 33\r")
(terminal-test:wait-for t "$ sleep 1; seq 31 33")

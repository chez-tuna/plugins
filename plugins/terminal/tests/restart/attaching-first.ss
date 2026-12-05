(import (tuna) (processes) (terminal) (terminal-test))

(define t (terminal:start #f))
(terminal-test:wait-for t "$ ")
(call-with-output-file "shell-pid" (lambda (p) (write (processes:pid (terminal:process t)) p)))

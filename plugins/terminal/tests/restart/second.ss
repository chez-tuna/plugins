(import (tuna) (test) (test-runner) (buffers) (processes) (terminal) (terminal-test))

(test "after a restart the shell's terminal comes back with its screen and scrollback and the same shell, which goes on in its folder; what it wrote meanwhile appears once"
  (test-runner:wait-until (lambda () (buffers:find "*terminal*")))
  (let ([t (buffers:find "*terminal*")])
    (check (terminal:terminal? t))
    (terminal-test:wait-for t "\n33\n$ ")
    (check-equal? (call-with-input-file "shell-pid" read) (processes:pid (terminal:process t)))
    (terminal:send! t "pwd\r")
    (terminal-test:wait-for t "\n/tmp\n$ ")
    (check-equal? (append '("$ cd /tmp; seq 1 30") (map (lambda (i) (number->string (+ i 1))) (iota 30))
                          '("$ sleep 1; seq 31 33" "31" "32" "33" "$ pwd" "/tmp" "$ "))
                  (filter (lambda (l) (not (string=? l ""))) (terminal-test:lines (terminal-test:text t))))
    (check (terminal:terminal? (buffers:find "*sleep*")))))

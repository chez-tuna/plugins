(import (tuna) (test) (test-runner) (buffers) (terminal) (terminal-test))

(test "after a SIGKILL with no screen saved, the terminal replays the shell's kept output: its screen is as an uninterrupted run's, and each title change, bell and reply happens once"
  (check-equal? '(("one") 1) (call-with-input-file "seen" read))
  (test-runner:wait-until (lambda () (buffers:find "*terminal*")))
  (let ([t (buffers:find "*terminal*")] [asker (buffers:find "*sh*")])
    (terminal-test:wait-for t "\nlate\n$ ")
    (check-equal? '("$ printf '\\033]0;one\\007\\007'; cd /tmp; seq 1 3" "1" "2" "3"
                    "$ sleep 1; printf '\\033]0;two\\007\\007'; echo late" "late" "$ ")
                  (filter (lambda (l) (not (string=? l ""))) (terminal-test:lines (terminal-test:text t))))
    (check-equal? "two" (terminal:title t))
    (check-equal? '(("two") 1) (list (getprop 'restart 'titles '()) (getprop 'restart 'bells 0)))
    (terminal-test:wait-for asker "done")
    (check-equal? 6 (bytevector-length (call-with-port (open-file-input-port "first") get-bytevector-all)))
    (check-equal? 0 (let ([bytes (call-with-port (open-file-input-port "again") get-bytevector-all)])
                      (if (eof-object? bytes) 0 (bytevector-length bytes))))))

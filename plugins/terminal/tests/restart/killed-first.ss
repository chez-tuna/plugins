(import (saved) (tuna) (test-runner) (processes) (terminal) (terminal-test))

(define t (terminal:start #f))
(define asker
  (terminal:start '("sh" "-c" "stty raw -echo; printf '\\033[6n'; dd bs=1 count=6 of=first 2>/dev/null; echo ready; dd bs=1 count=6 of=again </dev/tty 2>/dev/null & d=$!; (sleep 4; kill $d 2>/dev/null) & wait $d; echo done; sleep 600")))
(terminal-test:wait-for t "$ ")
(terminal:send! t "printf '\\033]0;one\\007\\007'; cd /tmp; seq 1 3\r")
(terminal-test:wait-for t "\n3\n$ ")
(terminal-test:wait-for asker "ready")
(terminal:send! t "sleep 1; printf '\\033]0;two\\007\\007'; echo late\r")
(terminal-test:wait-for t "echo late")
(call-with-output-file "seen" (lambda (p) (write (list (getprop 'restart 'titles '()) (getprop 'restart 'bells 0)) p)))
;; A crash loses what saved data had not yet written, so the terminals'
;; entries are waited for.
(define (saved-entries)
  (let ([file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(terminal) '%terminals))])
    (if (file-exists? file) (call-with-input-file file read) '())))
(test-runner:wait-until (lambda () (= 2 (length (saved-entries)))))
((foreign-procedure "kill" (int int) int) ((foreign-procedure "getpid" () int)) 9)

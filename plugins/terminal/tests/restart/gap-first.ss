(import (saved) (tuna) (test-runner) (terminal) (terminal-test))

(define t (terminal:start #f))
(terminal-test:wait-for t "$ ")
(terminal:send! t "seq 1 3000\r")
(terminal-test:wait-for t "\n3000\n$ ")
;; A crash loses what saved data had not yet written, so the terminals'
;; entries are waited for.
(define (saved-entries)
  (let ([file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(terminal) '%terminals))])
    (if (file-exists? file) (call-with-input-file file read) '())))
(test-runner:wait-until (lambda () (= 1 (length (saved-entries)))))
((foreign-procedure "kill" (int int) int) ((foreign-procedure "getpid" () int)) 9)

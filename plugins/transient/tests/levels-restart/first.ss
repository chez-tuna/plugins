(import (saved) (tuna) (test) (test-user) (test-runner) (minibuffer) (completion) (transient) (transient-test) (transient-test levels))

(test-user:show! "|one\n")

(test "C-x l 7 shows every entry"
  (test-user:press! "C-c l C-x l")
  (test-user:type! "7")
  (test-user:press! "RET")
  (check-equal? '(("a" "All" "--all") ("b" "Both" "--both")) (car (transient-test:menu)))
  (test-runner:wait-until (lambda () (file-exists? (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(transient) 'levels))))))

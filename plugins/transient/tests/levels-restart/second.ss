(import (tuna) (test) (test-user) (transient) (transient-test) (transient-test levels))

(test-user:show! "|one\n")

(test "after a restart the menu shows the entries up to the level set before it"
  (test-user:press! "C-c l")
  (check-equal? '(("a" "All" "--all") ("b" "Both" "--both")) (car (transient-test:menu))))

#!tuna
(import (processes) (processes-test family))

(define kinds '("user" "own" "leaving" "ignoring" "terminal" "left-group"))

(define (start-programs! folder)
  (define (file kind) (string-append folder "/" kind))
  (processes:start-for-user "sh" (processes-test/family:staying (file "user")))
  (processes:start "sh" (processes-test/family:staying (file "own")) (lambda (bytes end) (void)))
  (processes:start-for-user "sh" (processes-test/family:leaving (file "leaving") 600))
  (processes:start-for-user "sh" (processes-test/family:ignoring-hangup (file "ignoring")))
  (processes:start-for-user "sh" (processes-test/family:staying (file "terminal")) (processes:options [terminal '(24 . 80)]))
  (processes:start-for-user "sh" (processes-test/family:leaving-group (file "left-group")))
  (for-each (lambda (kind) (processes-test/family:wait-for-pids (file kind))) kinds))

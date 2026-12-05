(import (tuna) (test) (test-runner) (hooks) (buffers) (terminal) (processes-test holding))

;; The kill question is the user's to remove, as Emacs's
;; ghostel-query-before-killing is.
(test "a restored terminal killed before its program is reattached ends its program once the reattach is done, with no kill question"
  (test-runner:wait-until (lambda () (getprop 'terminal-test 'release #f)))
  (hooks:remove! buffers:kill-queries terminal:kill-query)
  (check-equal? #t (buffers:kill! (buffers:find "*terminal*")))
  (let ([resume (getprop 'terminal-test 'release #f)] [shell (call-with-input-file "shell-pid" read)])
    (resume void)
    (test-runner:wait-until (lambda () (not (processes-test/holding:running? shell))))))

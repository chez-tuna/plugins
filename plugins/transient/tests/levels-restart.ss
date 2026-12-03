(import (tuna) (test) (test-runner))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (completion))

(test "a menu's level outlasts a restart"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (for-each
      (lambda (file)
        (let-values ([(status errors) (test-runner:run-file file home)])
          (check-equal? 0 status)
          (check-equal? "" errors)))
      '("levels-restart/first.ss" "levels-restart/second.ss"))))

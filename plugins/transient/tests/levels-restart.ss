(import (tuna) (test) (test-runner))

(test "a menu's level outlasts a restart"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (for-each
      (lambda (file)
        (let-values ([(status errors) (test-runner:run-file file home)])
          (check-equal? 0 status)
          (check-equal? "" errors)))
      '("levels-restart/first.ss" "levels-restart/second.ss"))))

(import (test) (test-runner))

(define home (string-append (getenv "HOME") "/restarted"))

(define (passes file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "sidebars outlast a restart: their tabs in the user's order, the tab each shows, their widths, collapsed or not, and a tab closed stays closed"
  (passes "sidebar-restart/first.ss")
  (passes "sidebar-restart/second.ss"))

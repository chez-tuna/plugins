(import (tuna) (server))

(spawn-task
  (lambda (restore)
    (call-with-output-file (string-append (getenv "HOME") "/address")
      (lambda (p) (write (server:address) p)))))

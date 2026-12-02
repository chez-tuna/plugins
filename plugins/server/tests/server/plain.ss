(import (tuna))

(call-with-output-file (string-append (getenv "HOME") "/inherited")
  (lambda (p) (write (getenv "TUNA_SOCKET") p)))
(spawn-task (lambda (restore) (exit)))

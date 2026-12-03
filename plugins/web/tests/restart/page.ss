(import (tuna) (options) (web) (layout) (test-runner))

(define (home-file name) (string-append (getenv "HOME") "/" name))

(define again? (file-exists? (home-file "url")))

(options:set! web:port (call-with-input-file (home-file "port") read))

(test-runner:wait-for-batch)
(call-with-output-file (home-file (if again? "url-again" "url")) (lambda (p) (write (web:url) p)))
(test-runner:wait-until (lambda () (file-exists? (home-file (if again? "done" "go")))))
(if again? (exit) (restart))

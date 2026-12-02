(import (tuna) (options) (downloads) (downloads-test))

(downloads-test:launched!)
(downloads-test:define-tool! "1")
(options:set! downloads:when-missing (downloads:missing always))
(putenv "PATH" (string-append (downloads-test:base) "/slow-curl:" (getenv "PATH")))

(call-with-output-file (string-append (getenv "HOME") "/result") (lambda (p) (write (downloads-test:fetch 'test:tool) p)))

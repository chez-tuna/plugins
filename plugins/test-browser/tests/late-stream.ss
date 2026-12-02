(import (tuna) (test) (test-browser) (test-runner) (web) (tables) (cdp page) (layout) (echo-area))

(define (home-file path) (string-append (getenv "HOME") "/.config/tuna/" path))

;; Datastar opens the stream with the global fetch, which an early script
;; replaces before it runs. Holding the stream's fetch back stands for a
;; loaded machine, on which the page loads before its stream opens.
(call-with-output-file (home-file "late-stream.js")
  (lambda (p)
    (put-string p "const fetchNow = window.fetch;\n")
    (put-string p "window.fetch = (resource, options) => String(resource).includes(\"/screen\")\n")
    (put-string p "  ? new Promise((resolve) => setTimeout(resolve, 1000)).then(() => fetchNow(resource, options))\n")
    (put-string p "  : fetchNow(resource, options);\n"))
  'replace)

(tables:set! web:early-scripts 'late-stream "late-stream.js")
(test-runner:wait-for-batch)

(test "open returns once the page's stream has opened, though the page loaded before it"
  (let* ([page (test-browser:open)] [client (test-browser:client page)])
    (check (memq client (web:clients)))
    (echo-area:message! "Drawn")
    (test-browser:wait-for-applied page)
    (check-equal? '("Drawn") (test-browser:call (lambda () (map element-text (page-query page ".echo-area-message")))))))

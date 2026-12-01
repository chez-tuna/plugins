(import (tuna) (test) (test-runner) (test-user) (commands) (keys) (buffers) (views) (layout) (web) (files)
        (search) (replace) (completion-test picking))

;; Not through isearch-test, whose message writer records messages
;; rather than drawing them, so a message covering a question shows.

(define (home path) (string-append (getenv "HOME") "/" path))

(define (write-file! path text)
  (call-with-output-file (home path) (lambda (p) (put-string p text)) 'replace))

(mkdir (home "e"))
(write-file! "e/a.txt" "x1\n")
(write-file! "e/z.txt" "x2\n")

(define result #f)

(commands:define-command (replace-in-files)
  "Asks about the matches of x in a.txt and z.txt."
  (set! result (replace:query-replace-in-files! (web:current-client) (replace:make-query "x" search:literal) "y"
                                                (list (home "e/a.txt") (home "e/z.txt")))))

(keys:bind! keys:global "C-c r" replace-in-files)

(define (shown) (buffers:name (views:buffer (layout:selected-view))))

(define (session) (replace:current (test-user:client)))

(define (echo)
  (test-user:settle)
  (let ([found (test-user:elements (test-user:screen) "echo-area-message")])
    (and (pair? found) (test-user:element-text (car found)))))

(test "the next file's question shows in the echo area over the last file's end message"
  (test-user:press! "C-c r")
  (test-runner:wait-until session)
  (check-equal? "Query replacing x with y: (? for help) " (echo))
  (test-user:press! "y")
  (test-runner:wait-until (lambda () (and (session) (string=? "z.txt" (shown)))))
  (check-equal? "Query replacing x with y: (? for help) " (echo))
  (completion-test/picking:press-until-ended! "y" replace-in-files)
  (check-equal? "Replaced 2 occurrences in 2 files" (echo)))

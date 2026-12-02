(import (tuna) (test) (test-runner) (downloads-test))

(define home (getenv "HOME"))
(define pid-file (string-append home "/curl.pid"))

(downloads-test:make-tool-archive!)

(downloads-test:write-file! (string-append home "/stalling-curl/curl")
  (format "#!/bin/sh\necho $$ > '~a'\nwhile [ $# -gt 1 ]; do if [ \"$1\" = --output ]; then out=$2; fi; shift; done\nprintf partial >> \"$out\"\nexec sleep 60\n"
    pid-file))
(chmod (string-append home "/stalling-curl/curl") #o755)

;; A zombie keeps its /proc entry until its parent reaps it.
(define (running? pid)
  (let ([line (guard (c [(i/o-error? c) #f]) (call-with-input-file (format "/proc/~a/stat" pid) get-line))])
    (and (string? line)
         (let find-end ([i (fx- (string-length line) 1)])
           (if (char=? (string-ref line i) #\))
               (not (memv (string-ref line (fx+ i 2)) '(#\Z #\X)))
               (find-end (fx- i 1)))))))

(test "a quit while a download runs ends curl at once, and keeps the partial download for the next fetch to resume"
  (let ([started (real-time)])
    (let-values ([(status errors) (test-runner:run-file "quitting/fetcher.ss" (string-append home "/children/quitting"))])
      (check-equal? '(0 "") (list status errors)))
    (check (< (- (real-time) started) 30000))
    (let ([pid (call-with-input-file pid-file read)])
      (test-runner:wait-until (lambda () (not (running? pid)))))
    (check-equal? "partial" (downloads-test:read-file (string-append (downloads-test:version-folder 'test:tool "1") ".part")))
    (check-equal? #f (file-exists? (downloads-test:version-folder 'test:tool "1")))))

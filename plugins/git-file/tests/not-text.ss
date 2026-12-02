(import (tuna) (test) (test-runner) (buffers) (document) (git) (git-file) (git-test repositories))

(define git! git-test/repositories:git!)

(define repo
  (begin
    (git! "" "init" "-q" "-b" "main" "bytes")
    (call-with-port (open-file-output-port (git-test/repositories:path "bytes/data.dat") (file-options no-fail))
      (lambda (p) (put-bytevector p (make-bytevector 150000 #xFF))))
    (git! "bytes" "add" "data.dat")
    (git! "bytes" "commit" "-qm" "Adds data")
    (git:find-repository (git-test/repositories:path "bytes"))))

(test "a revision whose bytes are not text is not shown: git-file:visit-blob raises document:not-text-condition?, reported, and makes no buffer"
  (let* ([raised #f]
         [reports (test-runner:reports-during
                    (lambda ()
                      (guard (c [(document:not-text-condition? c) (set! raised #t)])
                        (git-file:visit-blob repo "HEAD" "data.dat"))))])
    (check-equal? '(#t ("more than 100000 bytes are not UTF-8, so the bytes are not text"))
                  (list raised (map condition-message reports)))
    (check-equal? '() (filter (lambda (b) (string=? "data.dat.~HEAD~" (buffers:name b))) (buffers:all)))))

(import (tuna) (test) (test-user) (test-runner) (options) (ask) (buffers) (views) (ui)
        (git) (git-mode) (git-status) (git-apply) (conflicts) (git-status-test) (git-test repositories))

(define git! git-test/repositories:git!)

;; No NUL, so git diffs the file as text, but past document:from-utf8's
;; limit of bytes that are not UTF-8, ahead of lines a merge conflicts on.
(define (write! last-line)
  (call-with-port (open-file-output-port (git-status-test:path "n/h.dat") (file-options no-fail))
    (lambda (p)
      (put-bytevector p (make-bytevector 150000 #xFF))
      (put-bytevector p (string->utf8 (string-append "\n1\n2\n3\n4\n5\n" last-line "\n"))))))

(define (contents) (call-with-port (open-file-input-port (git-status-test:path "n/h.dat")) get-bytevector-all))

(define repo
  (begin
    (git! "" "init" "-q" "-b" "main" "n")
    (write! "base")
    (git! "n" "add" "h.dat")
    (git! "n" "commit" "-qm" "base")
    (git! "n" "checkout" "-q" "-b" "other")
    (write! "other")
    (git! "n" "commit" "-qam" "other")
    (git! "n" "checkout" "-q" "main")
    (write! "main")
    (git! "n" "commit" "-qam" "main")
    (git-test/repositories:run! "n" "sh" "-c" "git merge -q other >/dev/null 2>&1 || true")
    (git:find-repository (git-status-test:path "n"))))

(options:set! ask:y-or-n-reader (lambda (question) #t))
(options:set! ask:yes-or-no-reader (lambda (question) #t))

(test "k on the combined hunk of a conflicted file whose bytes are not text says so and discards nothing, since its conflicts cannot be read"
  (git-status:show repo)
  (git-status-test:settle!)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(file . "h.dat") '(unstaged . #f)))
  (let ([before (contents)])
    (git-status-test:go-to-in! "+ other" '(file . "h.dat") '(unstaged . #f))
    (check-equal? '((document:from-utf8 "more than 100000 bytes are not UTF-8, so the bytes are not text"))
                  (git-status-test:press-reporting! "k"))
    (check (bytevector=? before (contents)))))

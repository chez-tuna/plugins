(import (tuna) (test) (options) (git) (git-test repositories))

(git-test/repositories:sample! "repo")

(define repo (git:find-repository (git-test/repositories:path "repo")))

(define marker (git-test/repositories:path "refused-once"))

;; A git whose first read of an object fails as it would before the commit
;; that makes the object, which lands before the next call.
(define wrapper (git-test/repositories:path "git-once"))

(call-with-output-file wrapper
  (lambda (p)
    (put-string p (string-append "#!/bin/sh\nfor a in \"$@\"; do\n  if [ \"$a\" = --filters ] && [ ! -e '" marker "' ]; then\n"
                                 "    touch '" marker "'; exit 128\n  fi\ndone\nexec git \"$@\"\n")))
  'replace)

(chmod wrapper #o755)

(test "an object that appears between git's read of it and the check that it exists is read again, not reported as a failure"
  (options:set! git:program wrapper)
  (check-equal? "alpha\nbeta\ngamma\n" (utf8->string (git:working-text repo "HEAD" "b.txt")))
  (check (file-exists? marker))
  (options:unset! git:program))

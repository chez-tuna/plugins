(import (tuna) (test) (test-runner) (options) (git) (git-test repositories))

(git-test/repositories:sample! "repo")

(define repo (git:find-repository (git-test/repositories:path "repo")))

(git-test/repositories:git! "repo" "config" "user.name" "Tuna")
(git-test/repositories:git! "repo" "config" "user.email" "tuna@example.org")

;; A git that fails its stash list as git does when refs/stash goes
;; between its check and its read, dropping the stash first or not.
(define (git-failing-list drop?)
  (let ([wrapper (git-test/repositories:path "git-list")])
    (call-with-output-file wrapper
      (lambda (p)
        (put-string p (string-append "#!/bin/sh\nfor a in \"$@\"; do\n  if [ \"$a\" = list ]; then\n"
                                     (if drop? "    git update-ref -d refs/stash\n" "")
                                     "    echo \"fatal: bad revision 'refs/stash'\" >&2; exit 128\n  fi\ndone\nexec git \"$@\"\n")))
      'replace)
    (chmod wrapper #o755)
    wrapper))

(define (stash!)
  (git-test/repositories:write-file! "repo/b.txt" "changed\n")
  (git-test/repositories:git! "repo" "stash"))

(test "a stash list that a drop of the last stash races is empty"
  (stash!)
  (check-equal? 1 (length (git:stashes repo)))
  (options:set! git:program (git-failing-list #t))
  (check-equal? '() (git:stashes repo))
  (options:unset! git:program))

(test "a stash list that fails while a stash is there raises"
  (stash!)
  (options:set! git:program (git-failing-list #f))
  (check (guard (c [(error? c) #t]) (git:stashes repo) #f))
  (options:unset! git:program))

(import (tuna) (test) (test-user) (options) (buffers) (kill-ring) (views) (layout) (git) (git-file) (git-links) (git-status-test)
        (git-test repositories) (git-links-test))

(define repo (git-links-test:repository! "proj"))

(define head (git-links-test:commit-of "proj" "HEAD"))

(define (copy-reporting! keys) (git-status-test:press-reporting! keys))

(git-links-test:visit! "proj/src/a.txt" 5)

(test "the visited file's address at point's line, by the current branch, goes on the kill ring and is said"
  (git-status-test:take-said!)
  (git-status-test:press! "C-c g c")
  (check-equal? (list "https://github.com/ada/proj/blob/main/src/a.txt#L5" '("https://github.com/ada/proj/blob/main/src/a.txt#L5"))
                (list (git-links-test:copied) (git-status-test:take-said!))))

(test "the remote's configured URL gives the address, not the one url.insteadOf rewrites"
  (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L5" (git-links-test:copied))
  (check (not (string=? "git@github.com:ada/proj.git" (git-status-test:git-out "proj" "remote" "get-url" "origin")))))

(test "a region over lines 5 to 9 that ends at line 10's start names lines 5 to 9; one inside a line names that line"
  (git-links-test:select! (git-links-test:line-start 5) (git-links-test:line-start 10))
  (git-status-test:press! "C-c g c")
  (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L5-L9" (git-links-test:copied))
  (git-links-test:select! (git-links-test:line-start 10) (+ 3 (git-links-test:line-start 5)))
  (git-status-test:press! "C-c g c")
  (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L5-L9" (git-links-test:copied))
  (git-links-test:select! (+ 1 (git-links-test:line-start 3)) (+ 4 (git-links-test:line-start 3)))
  (git-status-test:press! "C-c g c")
  (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L3" (git-links-test:copied))
  (views:set-mark! (layout:selected-view) #f)
  (views:set-point! (layout:selected-view) (git-links-test:line-start 5)))

(test "browse-file opens the address in the browser and puts nothing on the kill ring"
  (kill-ring:push! (list "before"))
  (test-user:take-page-calls!)
  (git-status-test:press! "C-c g o")
  (check-equal? (list '("https://github.com/ada/proj/blob/main/src/a.txt#L5") "before")
                (list (git-links-test:browsed) (git-links-test:copied))))

(test "C-u asks the remote, offering the branch's own; the answer's forge gives the address"
  (git-status-test:answer! "fork")
  (git-status-test:press! "C-u C-c g c")
  (check-equal? '("Remote (default origin): ") (git-status-test:take-asked!))
  (check-equal? "https://codeberg.org/bob/proj/src/branch/main/src/a.txt#L5" (git-links-test:copied)))

(test "C-u C-u inverts git-links:use-commit? for one link; the option names the commit"
  (git-status-test:press! "C-u C-u C-c g c")
  (check-equal? (string-append "https://github.com/ada/proj/blob/" head "/src/a.txt#L5") (git-links-test:copied))
  (options:set! git-links:use-commit? #t)
  (git-status-test:press! "C-c g c")
  (check-equal? (string-append "https://github.com/ada/proj/blob/" head "/src/a.txt#L5") (git-links-test:copied))
  (git-status-test:press! "C-u C-u C-c g c")
  (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L5" (git-links-test:copied))
  (options:unset! git-links:use-commit?))

(test "a negative argument names no lines"
  (git-status-test:press! "M-- C-c g c")
  (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt" (git-links-test:copied)))

(test "on a detached HEAD the address names the commit"
  (git-test/repositories:git! "proj" "checkout" "-q" "--detach")
  (git-status-test:press! "C-c g c")
  (check-equal? (string-append "https://github.com/ada/proj/blob/" head "/src/a.txt#L5") (git-links-test:copied))
  (git-test/repositories:git! "proj" "checkout" "-q" "main"))

(test "the remote: git-links:remote first, else the branch's branch.B.remote, else git:current-remote"
  (git-test/repositories:git! "proj" "config" "branch.main.remote" "fork")
  (git-status-test:press! "C-c g c")
  (check-equal? "https://codeberg.org/bob/proj/src/branch/main/src/a.txt#L5" (git-links-test:copied))
  (options:set! git-links:remote "origin")
  (git-status-test:press! "C-c g c")
  (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L5" (git-links-test:copied))
  (options:unset! git-links:remote)
  (git-test/repositories:git! "proj" "config" "branch.main.remote" ".")
  (git-status-test:press! "C-c g c")
  (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L5" (git-links-test:copied))
  (git-test/repositories:git! "proj" "config" "branch.main.remote" "origin"))

(test "in a blob buffer the address is the blob's version, by its commit"
  (let ([first (git-links-test:commit-of "proj" "HEAD~1")])
    (layout:switch-to-buffer (git-file:visit-blob repo (substring first 0 7) "src/a.txt"))
    (git-status-test:settle!)
    (views:set-point! (layout:selected-view) (git-links-test:line-start 2))
    (git-status-test:press! "C-c g c")
    (check-equal? (string-append "https://github.com/ada/proj/blob/" first "/src/a.txt#L2") (git-links-test:copied))))

(test "a buffer visiting no file, or a file outside a repository, is refused"
  (layout:switch-to-buffer (buffers:make (buffers:free-name "*scratch*") ""))
  (check-equal? '((git-links:copy-file "Not visiting a file")) (copy-reporting! "C-c g c"))
  (git-test/repositories:write-file! "loose.txt" "loose\n")
  (git-links-test:visit! "loose.txt" 1)
  (check-equal? '((git-links:copy-file "Not inside a Git repository")) (copy-reporting! "C-c g c")))

(test "a remote whose host no forge names is refused, naming the host"
  (git-test/repositories:git! "proj" "remote" "add" "self" "git@git.example.org:ada/proj.git")
  (options:set! git-links:remote "self")
  (git-links-test:visit! "proj/src/a.txt" 5)
  (check-equal? '((forges:file-address "No forge known for git.example.org; add it to forges:forges")) (copy-reporting! "C-c g c"))
  (options:unset! git-links:remote))

(test "browse-repository and copy-repository give the repository's page"
  (git-status-test:press! "C-c g r")
  (check-equal? "https://github.com/ada/proj" (git-links-test:copied))
  (test-user:take-page-calls!)
  (git-status-test:press! "C-c g R")
  (check-equal? '("https://github.com/ada/proj") (git-links-test:browsed)))

(test "a remote with no URL is refused, naming the command"
  (git-links-test:visit! "proj/src/a.txt" 5)
  (options:set! git-links:remote "nope")
  (check-equal? '((git-links:browse-file "Remote nope not found")) (copy-reporting! "C-c g o"))
  (options:unset! git-links:remote))

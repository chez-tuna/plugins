(import (tuna) (test) (test-runner) (processes) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(define write-file! git-test/repositories:write-file!)

(git-test/repositories:sample! "repo")

(define repo (git:find-repository (git-test/repositories:path "repo")))

(git! "repo" "stash" "-q" "-u")
(git! "repo" "branch" "merged" "HEAD~1")
(git! "repo" "checkout" "-q" "-b" "topic")
(git! "repo" "commit" "-q" "--allow-empty" "-m" "Topic commit")
(git! "repo" "push" "-q" "-u" "origin" "topic")
(git! "repo" "checkout" "-q" "main")
(git! "repo" "remote" "set-head" "origin" "main")
(git! "repo" "tag" "-a" "-m" "Version 1.0\n\nThe first." "v1.0" "HEAD~1")
(git! "repo" "tag" "v1.1")
(git! "repo" "stash" "pop" "-q" "--index")

(define (described b)
  (list (git:branch-name b) (git:branch-full-name b) (git:branch-current? b) (git:branch-upstream b) (git:branch-gone? b)
        (git:branch-ahead b) (git:branch-behind b) (git:branch-subject b) (git:branch-symbolic? b)))

(test "git:branches gives the local branches with their upstreams and counts, and a remote's branches, its HEAD symbolic"
  (check-equal? '(("main" "refs/heads/main" #t "origin/main" #f 1 0 "Second commit" #f)
                  ("merged" "refs/heads/merged" #f #f #f 0 0 "First commit" #f)
                  ("topic" "refs/heads/topic" #f "origin/topic" #f 0 0 "Topic commit" #f))
                (map described (git:branches repo "refs/heads")))
  (check-equal? '(("HEAD" #t "origin/main") ("main" #f #f) ("topic" #f #f))
                (map (lambda (b) (list (git:branch-name b) (git:branch-symbolic? b) (git:branch-upstream b)))
                     (git:branches repo "refs/remotes/origin")))
  (check-equal? '("merged") (map git:branch-name (git:branches repo "refs/heads" '("--merged=HEAD~1"))))
  (check-raises (test-runner:raised-with 'git:branch-name "not a branch") (git:branch-name "main")))

(test "a branch whose upstream is gone says so"
  (git! "repo" "branch" "-q" "--set-upstream-to=origin/topic" "merged")
  (git! "repo" "update-ref" "-d" "refs/remotes/origin/topic")
  (check-equal? '("origin/topic" #t)
                (let ([b (find (lambda (b) (equal? "merged" (git:branch-name b))) (git:branches repo "refs/heads"))])
                  (list (git:branch-upstream b) (git:branch-gone? b))))
  (git! "repo" "fetch" "-q" "origin"))

(test "git:tags gives each tag, an annotated tag's subject its message's, a lightweight tag's its commit's"
  (check-equal? '(("v1.0" "Version 1.0" #t) ("v1.1" "Second commit" #f))
                (map (lambda (t) (list (git:tag-name t) (git:tag-subject t) (git:tag-annotated? t))) (git:tags repo)))
  (let ([d (git:tag-details repo "v1.0")])
    (check-equal? '("Tuna <tuna@example.org>" "Version 1.0\n\nThe first.")
                  (list (git:tag-details-tagger d) (git:tag-details-message d)))
    (check (string? (git:tag-details-date d))))
  (check-equal? #f (git:tag-details repo "v1.1")))

(test "git:previous-branch gives @{-1}'s branch, or #f; git:merged? whether a branch's tip is in a target"
  (check-equal? "topic" (git:previous-branch repo))
  (check-equal? '(#t #f) (list (git:merged? repo "merged" "main") (git:merged? repo "topic" "main")))
  (check-raises git:failed-condition? (git:merged? repo "no-such" "main"))
  (git:init (git-test/repositories:path "fresh"))
  (check-equal? #f (git:previous-branch (git:find-repository (git-test/repositories:path "fresh")))))

(test "git:config-all gives every value of a key, '() for none"
  (git! "repo" "config" "--add" "remote.origin.pushurl" "one")
  (git! "repo" "config" "--add" "remote.origin.pushurl" "two")
  (check-equal? '("one" "two") (git:config-all repo "remote.origin.pushurl"))
  (check-equal? '() (git:config-all repo "remote.origin.nothing"))
  (git! "repo" "config" "--unset-all" "remote.origin.pushurl"))

(test "git:ls-remote runs as a logged command and gives each ref with its object"
  (let ([refs (git:ls-remote repo "origin" '("refs/heads/*"))])
    (check-equal? '("refs/heads/main" "refs/heads/topic") (map car refs))
    (check-equal? (utf8->string (git! "repo" "rev-parse" "topic")) (string-append (cdr (assoc "refs/heads/topic" refs)) "\n"))
    (check-equal? '("ls-remote" "origin" "refs/heads/*") (git:command-arguments (car (reverse (git:commands repo)))))))

(test "git:file-states gives each path's state for the status line: up to date, modified, added, removed, missing, conflict, or #f untracked"
  (write-file! "repo/added.txt" "new\n")
  (git! "repo" "add" "added.txt")
  (git! "repo" "rm" "-q" "--cached" "-f" "b.txt")
  (check-equal? '(("a.py" . modified) ("b.txt" . removed) ("gone.txt" . missing) ("added.txt" . added) ("new.txt" . #f))
                (git:file-states repo '("a.py" "b.txt" "gone.txt" "added.txt" "new.txt")))
  (git! "repo" "reset" "-q")
  (git! "repo" "checkout" "-q" "--" "a.py" "gone.txt")
  (check-equal? '(("a.py" . up-to-date)) (git:file-states repo '("a.py")))
  (check-equal? '() (git:file-states repo '()))
  (git-test/repositories:conflict! "conflicted")
  (check-equal? '(("f.txt" . conflict))
                (git:file-states (git:find-repository (git-test/repositories:path "conflicted")) '("f.txt"))))

(test "git:notes-refs gives the refs under refs/notes/, '() for none"
  (check-equal? '() (git:notes-refs repo))
  (git! "repo" "notes" "add" "-m" "A note" "HEAD")
  (git! "repo" "notes" "--ref=review" "add" "-m" "Looked" "HEAD")
  (check-equal? '("refs/notes/commits" "refs/notes/review") (git:notes-refs repo)))

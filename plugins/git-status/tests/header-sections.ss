(import (tuna) (test) (test-user) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-status-test)
        (git-test repositories))

(define git! git-test/repositories:git!)

(define repo (git-status-test:fresh! "repo"))

(git! "" "init" "-q" "--bare" "-b" "main" "fork.git")
(git! "repo" "remote" "add" "fork" "../fork.git")
(git! "repo" "push" "-q" "fork" "main")
(git! "repo" "config" "branch.main.pushRemote" "fork")
(git! "repo" "tag" "-a" "-m" "Version 1.0" "v1.0" "HEAD~1")
(git-mode:refresh-repository repo)
(git-status-test:settle!)

(define (line-section text)
  (git-status-test:go-to! text)
  (let ([s (ui:section-at (git-status-test:view))]) (list (ui:section-type s) (ui:section-value s))))

(test "the Head:, Merge: and Push: lines are branch sections of the branch, its upstream and its push branch; the Tag: line a tag section"
  (check-equal? '("Head:     main long" "Merge:    origin/main First commit" "Push:     fork/main long" "Tag:      v1.0 (1)")
                (list-head (git-status-test:status) 4))
  (check-equal? '((branch "main") (branch "origin/main") (branch "fork/main") (tag "v1.0"))
                (map line-section '("Head:" "Merge:" "Push:" "Tag:"))))

(test "on a detached HEAD the Head: line is a commit section of HEAD"
  (git! "repo" "checkout" "-q" "--detach")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (check-equal? (list 'commit (substring (git-status-test:git-out "repo" "rev-parse" "HEAD") 0 40)) (line-section "Head:"))
  (git! "repo" "checkout" "-q" "main")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(test "a stash row is a stash section, its value stash@{N}; the Stashes heading a stashes section of refs/stash, hidden at first"
  (git-test/repositories:write-file! "repo/s.txt" "s\n")
  (git! "repo" "add" "s.txt")
  (git! "repo" "stash" "push" "-q" "-m" "Stashed work" "--" "s.txt")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (check (member "Stashes (1)…" (git-status-test:status)))
  (let ([heading (git-status-test:section '(stashes . "refs/stash"))])
    (check-equal? '(stashes "refs/stash") (list (ui:section-type heading) (ui:section-value heading)))
    (ui:show-section! (git-status-test:view) heading))
  (check (member "stash@{0} On main: Stashed work" (git-status-test:status)))
  (check-equal? '(stash "stash@{0}") (line-section "stash@{0}")))

(test "with no initial section chosen, point starts on the first section after the headers, which are not sections of their own list"
  (buffers:kill! (git-status-test:status-buffer))
  (git-status:show repo)
  (git-status-test:settle!)
  (check-equal? "Untracked files (1)" (git-status-test:point-line)))

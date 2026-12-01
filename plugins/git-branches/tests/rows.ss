(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status)
        (git-diff) (git-branches) (editing) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-branches-test:refs! "repo"))

(define git! git-test/repositories:git!)

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define (press! keys) (git-status-test:press! keys))

(define (branches) (git-branches-test:branches "repo"))

(define (branch? name) (not (string=? "" (git-branches-test:out "repo" "for-each-ref" "--format=%(refname)" (string-append "refs/heads/" name)))))

(define (config key) (git-branches-test:config "repo" key))

(define (asked) (git-branches-test:take-asked!))

(define answer! git-branches-test:answer!)

(define status-view (git-status-test:view))

(define (show-refs!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (press! "y"))

(define (back-to-status!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(test "with git-branches:rename-push-target at local-only, b m asks nothing about the push remote"
  (git! "repo" "config" "remote.pushDefault" "origin")
  (options:set! git-branches:rename-push-target (git-branches:push-target local-only))
  (answer! "topic" "topic2")
  (press! "b m")
  (options:unset! git-branches:rename-push-target)
  (git! "repo" "config" "--unset" "remote.pushDefault")
  (check-equal? '("Rename branch (default main): " "Rename branch 'topic' to: ") (asked))
  (check (member "origin/topic" (git:remote-branches repo)))
  (git! "repo" "branch" "-m" "topic2" "topic"))

(test "with it at none, b m leaves push settings to git, which moves them with the branch"
  (git! "repo" "config" "branch.topic.pushRemote" "fork")
  (options:set! git-branches:rename-push-target (git-branches:push-target none))
  (answer! "topic" "topic2")
  (press! "b m")
  (options:unset! git-branches:rename-push-target)
  (check-equal? '("Rename branch (default main): " "Rename branch 'topic' to: ") (asked))
  (check-equal? '("fork" #f) (list (config "branch.topic2.pushRemote") (config "branch.topic.pushRemote")))
  (git! "repo" "branch" "-m" "topic2" "topic")
  (git! "repo" "config" "--unset" "branch.topic.pushRemote"))

(test "b k naming a name both a branch and a tag hold says it is ambiguous and deletes nothing"
  (git! "repo" "tag" "merged" "merged")
  (answer! "merged")
  (check-equal? '((git-branches:delete "merged is ambiguous; please cleanup using git directly")) (git-status-test:press-reporting! "b k"))
  (asked)
  (check (branch? "merged"))
  (git! "repo" "tag" "-d" "merged"))

(test "b k over several branch rows lists them and asks once, then asks about the unmerged ones; n keeps those"
  (show-refs!)
  (git-status-test:go-to! "merged")
  (press! "C-SPC")
  (git-status-test:go-to! "topic")
  (answer! #t #f)
  (git-status-test:press-reporting! "k")
  (check-equal? '("merged\ntopic\n\nDelete 2 branches? " "Delete unmerged branch topic? ") (asked))
  (check-equal? '(#f #t) (list (branch? "merged") (branch? "topic")))
  (press! "C-g")
  (git! "repo" "branch" "merged" "main~2"))

(test "a setting changed in the branch menu refreshes the repository's Git buffers: u unsets the upstream and Merge: goes"
  (back-to-status!)
  (check (exists (lambda (l) (git-status-test:contains? l "Merge:")) (git-status-test:status)))
  (press! "b u")
  (test-runner:wait-until (lambda () (not (exists (lambda (l) (git-status-test:contains? l "Merge:")) (git-status-test:status)))))
  (press! "C-g")
  (git! "repo" "branch" "--set-upstream-to=origin/main" "main"))

(test "with git-branches:refs-descriptions? on, another branch's description shows in place of its subject"
  (git! "repo" "config" "branch.topic.description" "Topic work")
  (options:set! git-branches:refs-descriptions? #t)
  (show-refs!)
  (options:unset! git-branches:refs-descriptions?)
  (check (exists (lambda (l) (and (git-status-test:contains? l "topic") (git-status-test:contains? l "Topic work"))) (git-status-test:status)))
  (git! "repo" "config" "--unset" "branch.topic.description"))

(test "SPC on a branch row in the refs buffer shows its commit without selecting it"
  (git-status-test:go-to! "topic")
  (let ([refs (git-status-test:shown-buffer)])
    (press! "SPC")
    (check-equal? refs (git-status-test:shown-buffer))
    (check (exists (lambda (v) (git-status-test:contains? (buffers:name (views:buffer v)) "git-revision")) (layout:views)))))

(test "b b on a detached HEAD's own commit does not offer it, and heads/NAME checks out NAME"
  (back-to-status!)
  (git! "repo" "checkout" "-q" "--detach" "main")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Head:")
  (answer! "heads/topic")
  (press! "b b")
  (check-equal? '("Checkout (default main): ") (asked))
  (test-runner:wait-until (lambda () (equal? '("checkout" "topic") (last-command))))
  (git! "repo" "checkout" "-q" "main"))

(test "b c with a stash as the start runs git stash branch"
  (back-to-status!)
  (answer! "stash@{0}" "from-stash")
  (press! "b c")
  (asked)
  (test-runner:wait-until (lambda () (equal? '("stash" "branch" "from-stash" "stash@{0}") (last-command)))))

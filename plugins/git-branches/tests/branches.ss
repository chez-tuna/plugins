(import (tuna) (test) (test-user) (test-runner) (hooks) (options) (buffers) (views) (layout) (layout-split) (ui) (git) (git-mode)
        (git-status) (git-branches) (transient-test) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-branches-test:refs! "repo"))

(define git! git-test/repositories:git!)

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define (press! keys) (git-status-test:press! keys))

(define (head) (git-branches-test:head "repo"))

(define (branches) (git-branches-test:branches "repo"))

(define (asked) (git-branches-test:take-asked!))

(define answer! git-branches-test:answer!)

;; The menu shows at once and reads its values in a task, so this waits
;; for them.
(define (menu-shows! keys)
  (press! keys)
  (test-runner:wait-until (lambda () (let ([m (transient-test:menu)]) (and m (equal? "Configure main" (car (cadr m)))))))
  (transient-test:menu))

(test "b shows the branch menu: the branch's settings, then Checkout, Create and Do"
  (let ([m (menu-shows! "b")])
    (check-equal? '("Branch" ("Configure main" ("d" "branch.main.description unset") ("u" "branch.main.merge refs/heads/main / branch.main.remote origin")
                              ("r" "branch.main.rebase") ("p" "branch.main.pushRemote"))
                    ("Configure repository defaults" ("R" "pull.rebase") ("P" "remote.pushDefault"))
                    ("Checkout" ("b" "branch/revision") ("l" "local branch") ("c" "new branch") ("s" "new spin-off"))
                    ("Create" ("n" "new branch") ("S" "new spin-out"))
                    ("Do" ("C" "configure...") ("m" "rename") ("x" "reset") ("k" "delete")))
                  m))
  (press! "C-g"))

(test "b b on the Head: line, the current branch, offers the previous branch, and checks out the answer as a command; b b again offers the previous one"
  (git-status-test:go-to! "Head:")
  (git! "repo" "stash" "-q")
  (answer! "topic")
  (git-status-test:take-said!)
  (press! "b b")
  (check-equal? '(("Checkout (default topic): ") ("checkout" "topic") ("Git finished") "topic") (list (asked) (last-command) (git-status-test:take-said!) (head)))
  (check-equal? "Head:     topic Topic commit" (car (git-status-test:status)))
  (answer! "")
  (press! "b b")
  (check-equal? '(("Checkout (default main): ") "main") (list (asked) (head)))
  (git! "repo" "stash" "pop" "-q" "--index"))

(test "b b with point on a branch row other than the current one offers it; a tag or remote branch checks out detached"
  (git! "repo" "stash" "-q")
  (git-status-test:go-to! "Merge:")
  (answer! "")
  (press! "b b")
  (check-equal? '("Checkout (default origin/main): ") (asked))
  (check-equal? "HEAD" (head))
  (git! "repo" "checkout" "-q" "main")
  (git! "repo" "stash" "pop" "-q" "--index")
  (git-status-test:settle!))

(test "b b over changes git would overwrite fails: Git error, and the status buffer's error header"
  (git-test/repositories:write-file! "repo/t.txt" "mine\n")
  (answer! "topic")
  (git-status-test:take-said!)
  (press! "b b")
  (check-equal? '("Git error: The following untracked working tree files would be overwritten by checkout: [Type $ for details]")
                (git-status-test:take-said!))
  (check-equal? "GitError! " (substring (car (git-status-test:status)) 0 10))
  (asked)
  (delete-file (git-status-test:path "repo/t.txt")))

(test "b l offers local branches and remote branches with no local one; a remote branch makes a local branch from it, its pushRemote that remote; over changes it refuses"
  (git! "repo" "push" "-q" "fork" "main:refs/heads/side")
  (git! "repo" "fetch" "-q" "fork")
  (answer! "fork/side")
  (check-equal? '((git-branches:checkout-local "Cannot checkout when there are uncommitted changes")) (git-status-test:press-reporting! "b l"))
  (check-equal? '("Checkout branch: ") (asked))
  (git! "repo" "stash" "-q")
  (answer! "fork/side")
  (press! "b l")
  (asked)
  (check-equal? '("side" "fork" "fork/side\n")
                (list (head) (git-branches-test:config "repo" "branch.side.pushRemote") (git-branches-test:out "repo" "rev-parse" "--abbrev-ref" "side@{upstream}")))
  (git! "repo" "checkout" "-q" "main")
  (git! "repo" "stash" "pop" "-q" "--index")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(test "b c asks the start, then the name, refusing one that exists or git refuses, and makes and checks out the branch"
  (answer! "main" "topic" "bad..name" "feature")
  (press! "b c")
  (check-equal? '("Create and checkout branch starting at (default main): " "Name for new branch: " "[conflicts with existing branch] Name for new branch: "
                  "[not a valid branch name] Name for new branch: ")
                (asked))
  (check-equal? '("feature" ("checkout" "-b" "feature" "main")) (list (head) (last-command))))

(test "with name-first, b n asks the name first, then the start, and makes the branch without checking it out"
  (options:set! git-branches:question-order (git-branches:order name-first))
  (answer! "fromtag" "v1.0")
  (press! "b n")
  (options:unset! git-branches:question-order)
  (check-equal? '("Create branch named: " "Create branch fromtag starting at (default feature): ") (asked))
  (check-equal? '("feature" ("branch" "fromtag" "v1.0")) (list (head) (last-command))))

(test "an entry of git-branches:upstream-choosers sets a new branch's upstream; prefer-remote-upstream gives a branch from main origin/main"
  (git! "repo" "checkout" "-q" "main")
  (hooks:add! git-branches:upstream-choosers (git-branches:prefer-remote-upstream '("main")))
  (git! "repo" "push" "-q" "origin" "main")
  (answer! "main" "tracked")
  (press! "b n")
  (asked)
  (check-equal? "origin/main\n" (git-branches-test:out "repo" "rev-parse" "--abbrev-ref" "tracked@{upstream}")))

(test "b m renames a branch, -M with C-u; the same name is refused"
  (answer! "fromtag" "renamed")
  (press! "b m")
  (check-equal? '(("Rename branch (default main): " "Rename branch 'fromtag' to: ") ("branch" "-m" "fromtag" "renamed")) (list (asked) (last-command)))
  (answer! "renamed" "renamed")
  (check-equal? '((git-branches:rename "Old and new branch names are the same")) (git-status-test:press-reporting! "b m"))
  (asked))

(test "b m on a branch whose pushRemote alone names the remote moves the setting, which leaves the old name with no push remote, and asks nothing more"
  (git! "repo" "config" "branch.topic.pushRemote" "origin")
  (answer! "topic" "topic3")
  (press! "b m")
  (check-equal? '("Rename branch (default main): " "Rename branch 'topic' to: ") (asked))
  (check-equal? '("origin" #f) (list (git-branches-test:config "repo" "branch.topic3.pushRemote") (git-branches-test:config "repo" "branch.topic.pushRemote")))
  (check (member "origin/topic" (git:remote-branches repo)))
  (git! "repo" "branch" "-m" "topic3" "topic")
  (git! "repo" "config" "--unset" "branch.topic.pushRemote"))

(test "b m with remote.pushDefault naming the remote asks to rename the branch there too"
  (git! "repo" "config" "remote.pushDefault" "origin")
  (answer! "topic" "topic2" #t)
  (press! "b m")
  (git! "repo" "config" "--unset" "remote.pushDefault")
  (check-equal? '("Rename branch (default main): " "Rename branch 'topic' to: " "Also rename \"topic\" to \"topic2\" on \"origin\"? ") (asked))
  (check (member "origin/topic2" (git:remote-branches repo)))
  (check (not (member "origin/topic" (git:remote-branches repo)))))

(test "b x moves another branch with update-ref, and resets the current one asking first over changes"
  (answer! "renamed" "main")
  (press! "b x")
  (check-equal? '(("Reset branch (default main): " "Reset renamed to (default main): ")
                  ("update-ref" "-m" "reset: moving to main" "refs/heads/renamed" "main"))
                (list (asked) (last-command)))
  (answer! "main" "origin/main" #f)
  (check-equal? '((git-branches:reset "Abort")) (git-status-test:press-reporting! "b x"))
  (check-equal? '("Reset branch (default main): " "Reset main to (default origin/main): " "Uncommitted changes will be lost.  Proceed? ") (asked)))

(test "b k deletes a merged branch asking nothing; an unmerged one asks first; its pushRemote goes"
  (git! "repo" "config" "branch.merged.pushRemote" "fork")
  (answer! "merged")
  (press! "b k")
  (check-equal? '(("Delete branch (default main): ") #f #f) (list (asked) (member "merged" (branches)) (git-branches-test:config "repo" "branch.merged.pushRemote")))
  (answer! "topic2" #t)
  (press! "b k")
  (check-equal? '(("Delete branch (default main): " "Delete unmerged branch topic2? ") #f) (list (asked) (member "topic2" (branches)))))

(test "b k on a branch pushed to its upstream but not merged into the current branch asks first; n keeps it"
  (git! "repo" "branch" "pushed" "fork/topic")
  (git! "repo" "push" "-q" "origin" "pushed")
  (git! "repo" "branch" "-q" "--set-upstream-to=origin/pushed" "pushed")
  (answer! "pushed" #f)
  (check-equal? '((git-branches:delete "Abort")) (git-status-test:press-reporting! "b k"))
  (check-equal? '("Delete branch (default main): " "Delete unmerged branch pushed? ") (asked))
  (check (member "pushed" (branches)))
  (answer! "pushed" #t)
  (press! "b k")
  (check-equal? '(("Delete branch (default main): " "Delete unmerged branch pushed? ") #f) (list (asked) (member "pushed" (branches)))))

(test "b k on a branch merged into the current branch but not into its upstream asks first"
  (git! "repo" "stash" "-q")
  (git! "repo" "checkout" "-q" "-b" "ahead" "HEAD~2")
  (git! "repo" "push" "-q" "origin" "ahead")
  (git! "repo" "branch" "-q" "--set-upstream-to=origin/ahead" "ahead")
  (git! "repo" "commit" "-q" "--allow-empty" "-m" "Ahead of its upstream")
  (git! "repo" "checkout" "-q" "main")
  (git! "repo" "merge" "-q" "--no-edit" "ahead")
  (git! "repo" "stash" "pop" "-q" "--index")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (answer! "ahead" #f)
  (git-status-test:press-reporting! "b k")
  (check-equal? '("Delete branch (default main): " "Delete unmerged branch ahead? ") (asked))
  (check (member "ahead" (branches))))

(test "b k d on the current branch with commits no other branch holds asks before branch -D; n keeps it"
  (git! "repo" "stash" "-q")
  (git! "repo" "checkout" "-q" "-b" "unique")
  (git! "repo" "commit" "-q" "--allow-empty" "-m" "Only here")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (answer! "unique" "d" #f)
  (check-equal? '((git-mode:confirm "Abort")) (git-status-test:press-reporting! "b k"))
  (check-equal? '("Delete branch (default unique): " "Branch unique is checked out.  " "Delete unmerged branch unique? ") (asked))
  (check (member "unique" (branches)))
  (git! "repo" "checkout" "-q" "main")
  (git! "repo" "branch" "-q" "-D" "unique")
  (git! "repo" "stash" "pop" "-q" "--index")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(test "b k on the current branch asks one key: d detaches HEAD and deletes it, c checks out its target first, a aborts"
  (git! "repo" "checkout" "-q" "-b" "doomed")
  (answer! "doomed" "a")
  (check-equal? '((git-branches:delete "Abort")) (git-status-test:press-reporting! "b k"))
  (check-equal? '("Delete branch (default main): " "Branch doomed is checked out.  ") (asked))
  (answer! "doomed" "c")
  (press! "b k")
  (asked)
  (check-equal? '("main" #f) (list (head) (member "doomed" (branches)))))

(test "b k on a remote branch not merged asks first, then whether to delete it on its remote; n deletes the tracking ref alone"
  (answer! "fork/topic" #t #f)
  (press! "b k")
  (check-equal? '("Delete branch (default main): " "Delete unmerged branch fork/topic? " "Deleting local refs/remotes/fork/topic.  Also delete on fork? ") (asked))
  (check-equal? #f (member "fork/topic" (git:remote-branches repo)))
  (answer! "origin/topic2" #t #t)
  (press! "b k")
  (asked)
  (check-equal? '(("push" "--delete" "--no-verify" "origin" "refs/heads/topic2") #f)
                (list (last-command) (member "origin/topic2" (git:remote-branches repo)))))

(define (ls-remotes-ended)
  (length (filter (lambda (c) (and (equal? "ls-remote" (car (git:command-arguments c))) (git:command-exit c))) (git:commands repo))))

(test "b k y on a remote branch the remote refuses to delete keeps its tracking ref; one the remote no longer has loses it"
  (git! "repo" "push" "-q" "origin" "main:refs/heads/kept")
  (git! "repo" "update-ref" "refs/remotes/origin/vanished" "HEAD")
  (let ([hook (git-status-test:path "origin-repo.git/hooks/pre-receive")])
    (call-with-output-file hook (lambda (p) (put-string p "#!/bin/sh\nexit 1\n")))
    (chmod hook #o755)
    (let ([before (ls-remotes-ended)])
      (answer! "origin/kept" #t)
      (press! "b k")
      (asked)
      (test-runner:wait-until (lambda () (> (ls-remotes-ended) before)))
      (git-status-test:settle!))
    (delete-file hook))
  (check (member "origin/kept" (git:remote-branches repo)))
  (answer! "origin/vanished" #t)
  (press! "b k")
  (asked)
  (test-runner:wait-until (lambda () (not (member "origin/vanished" (git:remote-branches repo)))))
  (git! "repo" "push" "-q" "origin" ":refs/heads/kept"))

(test "k on the Head: line deletes the branch at point, its name the default; R renames it"
  (git! "repo" "branch" "spare")
  (git! "repo" "checkout" "-q" "spare")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Head:")
  (answer! "" "a")
  (git-status-test:press-reporting! "k")
  (check-equal? '("Delete branch (default spare): " "Branch spare is checked out.  ") (asked))
  (answer! "" "spare2")
  (press! "R")
  (check-equal? '("Rename branch (default spare): " "Rename branch 'spare' to: ") (asked))
  (check-equal? "spare2" (head))
  (git! "repo" "checkout" "-q" "main"))

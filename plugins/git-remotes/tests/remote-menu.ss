(import (tuna) (test) (test-user) (test-runner) (options) (commands) (buffers) (views) (layout) (git) (git-mode) (git-status) (git-branches)
        (git-remotes) (transient-test) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-branches-test:refs! "repo"))

(define git! git-test/repositories:git!)

(define (config key) (git-branches-test:config "repo" key))

(define (asked) (git-branches-test:take-asked!))

(define answer! git-branches-test:answer!)

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define (press! keys) (git-status-test:press! keys))

(define (menu-shows! keys heading)
  (press! keys)
  (test-runner:wait-until (lambda () (let ([m (transient-test:menu)]) (and m (pair? (cdr m)) (equal? heading (car (cadr m))))))))

(test "M shows the remote menu for the current remote: its variables, the argument for add, and the actions"
  (menu-shows! "M" "Variables of origin")
  (test-runner:wait-until (lambda () (equal? '("u" "remote.origin.url ../origin-repo.git") (cadr (cadr (transient-test:menu))))))
  (check-equal? '(("Arguments for add" ("- f" "Fetch after add" "*-f"))
                  ("Actions" ("a" "Add") ("r" "Rename") ("k" "Remove") ("C" "Configure...") ("p" "Prune stale branches") ("P" "Prune stale refspecs")))
                (list-tail (transient-test:menu) 2))
  (check-equal? '("U" "s" "S" "O" "h") (map car (cddr (cadr (transient-test:menu))))))

(test "u asks the URLs, joined by a comma, and adds and deletes them to match; O cycles tagOpt"
  (answer! "../origin-repo.git, ../mirror.git")
  (press! "u")
  (check-equal? '("remote.origin.url: ") (asked))
  (check-equal? '("../origin-repo.git" "../mirror.git") (git:config-all repo "remote.origin.url"))
  (answer! "../origin-repo.git")
  (press! "u")
  (asked)
  (check-equal? '("../origin-repo.git") (git:config-all repo "remote.origin.url"))
  (press! "O")
  (test-runner:wait-until (lambda () (equal? "--no-tags" (config "remote.origin.tagOpt"))))
  (press! "C-g"))

(test "u deletes exactly the URLs left out of the answer, though git takes each as a pattern"
  (menu-shows! "M" "Variables of origin")
  (answer! "../origin-repo.git, ../origin-repo.git2, ../other.git")
  (press! "u")
  (asked)
  (answer! "../origin-repo.git2, ../other.git")
  (press! "u")
  (asked)
  (check-equal? '("../origin-repo.git2" "../other.git") (git:config-all repo "remote.origin.url"))
  (answer! "../origin-repo.git")
  (press! "u")
  (asked)
  (check-equal? '("../origin-repo.git") (git:config-all repo "remote.origin.url"))
  (press! "C-g"))

(test "U sets every fetch refspec of the answer, separated by commas"
  (menu-shows! "M" "Variables of origin")
  (answer! "+refs/heads/*:refs/remotes/origin/*, +refs/tags/x:refs/tags/x")
  (press! "U")
  (check-equal? '("remote.origin.fetch: ") (asked))
  (check-equal? '("+refs/heads/*:refs/remotes/origin/*" "+refs/tags/x:refs/tags/x") (git:config-all repo "remote.origin.fetch"))
  (answer! "+refs/heads/*:refs/remotes/origin/*")
  (press! "U")
  (asked)
  (check-equal? '("+refs/heads/*:refs/remotes/origin/*") (git:config-all repo "remote.origin.fetch"))
  (press! "C-g"))

(test "M a adds a remote, fetched, with origin's URL renamed as its suggestion, and asks to make it remote.pushDefault while unset"
  (answer! "third" "../fork-repo.git" #t)
  (press! "M a")
  (check-equal? '("Remote name: " "Remote url: " "Set remote.pushDefault to \"third\"? ") (asked))
  (check-equal? '(("remote" "add" "-f" "third" "../fork-repo.git") "third")
                (list (git:command-arguments (cadr (reverse (git:commands repo)))) (config "remote.pushDefault"))))

(test "M r renames a remote and the push settings that name it; M k removes one and unsets them"
  (git! "repo" "config" "branch.topic.pushRemote" "third")
  (answer! "third" "fourth")
  (press! "M r")
  (check-equal? '("Rename remote (default origin): " "Rename third to: ") (asked))
  (check-equal? '("fourth" "fourth") (list (config "remote.pushDefault") (config "branch.topic.pushRemote")))
  (answer! "fourth")
  (press! "M k")
  (check-equal? '("Delete remote (default origin): ") (asked))
  (check-equal? '(#f #f) (list (config "remote.pushDefault") (config "branch.topic.pushRemote")))
  (check (not (member "fourth" (git:remotes repo)))))

(test "M p prunes a remote's stale branches; M P with no stale refspec says so"
  (answer! "fork")
  (press! "M p")
  (check-equal? '(("Prune stale branches of remote (default origin): ") ("remote" "prune" "fork")) (list (asked) (last-command)))
  (git-status-test:take-said!)
  (answer! "fork")
  (press! "M P")
  (asked)
  (check-equal? '("No stale refspecs for remote \"fork\"") (git-status-test:take-said!)))

(test "M P with a stale refspec asks, then unsets it and deletes its tracking branches"
  (git! "repo" "config" "--add" "remote.fork.fetch" "+refs/heads/gone/*:refs/remotes/fork/gone/*")
  (git! "repo" "update-ref" "refs/remotes/fork/gone/x" "HEAD")
  (answer! "fork" #t)
  (press! "M P")
  (check-equal? '("Prune refspecs of remote (default origin): " "Prune stale refspec +refs/heads/gone/*:refs/remotes/fork/gone/* and branch refs/remotes/fork/gone/x? ") (asked))
  (check-equal? '("+refs/heads/*:refs/remotes/fork/*") (git:config-all repo "remote.fork.fetch"))
  (check (not (member "fork/gone/x" (git:remote-branches repo)))))

(test "P o pushes a branch read to a remote branch read; P T a tag; P t every tag; P m the matching branches"
  (answer! "topic" "fork/other")
  (press! "P o")
  (check-equal? '(("Push: " "Push topic to (default origin/topic): ") ("push" "-v" "fork" "topic:refs/heads/other"))
                (list (asked) (last-command)))
  (answer! "v1.0" "fork")
  (press! "P T")
  (check-equal? '(("Push tag: " "Push v1.0 to remote (default origin): ") ("push" "fork" "v1.0")) (list (asked) (last-command)))
  (answer! "origin")
  (press! "P t")
  (check-equal? '("push" "origin" "--tags") (last-command))
  (answer! "fork")
  (press! "P m")
  (asked)
  (check-equal? '("push" "-v" "fork" ":") (last-command)))

(test "P r pushes refspecs read, separated by commas"
  (answer! "fork" "main:refs/heads/a,topic:refs/heads/b")
  (press! "P r")
  (check-equal? '(("Push to remote (default origin): " "Push refspec,s: ") ("push" "-v" "fork" "main:refs/heads/a" "topic:refs/heads/b"))
                (list (asked) (last-command))))

(test "f u fetches the current remote asking nothing; f o one branch; f r a refspec read from the remote's refs"
  (press! "f u")
  (check-equal? '(() ("fetch" "origin")) (list (asked) (last-command)))
  (answer! "fork" "topic")
  (press! "f o")
  (check-equal? '(("Fetch from remote or url (default origin): " "Fetch branch: ") ("fetch" "fork" "topic")) (list (asked) (last-command)))
  (answer! "fork" "refs/heads/main")
  (press! "f r")
  (check-equal? '(("Fetch from remote or url (default origin): " "Fetch using refspec: ") ("fetch" "fork" "refs/heads/main"))
                (list (asked) (last-command))))

(test "C in the push menu shows the current branch's configuration, asking nothing; r in the pull menu cycles branch.BRANCH.rebase"
  (menu-shows! "P C" "Configure main")
  (check-equal? '() (asked))
  (press! "C-g")
  (press! "F")
  (test-runner:wait-until (lambda () (equal? '("Configure" ("r" "branch.main.rebase") ("C" "variables...")) (list-ref (transient-test:menu) 3))))
  (press! "r")
  (test-runner:wait-until (lambda () (equal? "true" (config "branch.main.rebase"))))
  (press! "C-g"))

(test "the push menu's p describes a push branch the remote lacks, and an invalid push remote"
  (git! "repo" "checkout" "-q" "-b" "spare")
  (git! "repo" "config" "branch.spare.pushRemote" "fork")
  (press! "P")
  (test-runner:wait-until (lambda () (equal? '("p" "fork/spare, creating it") (cadr (list-ref (transient-test:menu) 2)))))
  (press! "C-g")
  (press! "F")
  (test-runner:wait-until (lambda () (equal? '("p" "pushRemote, replacing non-existent") (cadr (list-ref (transient-test:menu) 2)))))
  (press! "C-g")
  (git! "repo" "config" "branch.spare.pushRemote" "nowhere")
  (press! "P")
  (test-runner:wait-until (lambda () (equal? '("p" "pushRemote, replacing invalid") (cadr (list-ref (transient-test:menu) 2)))))
  (press! "C-g")
  (git! "repo" "checkout" "-q" "main"))

(test "S asks remote.R.push and sets it, an empty answer unsetting it; h cycles followRemoteHEAD"
  (menu-shows! "M" "Variables of origin")
  (answer! "refs/heads/main:refs/heads/main")
  (press! "S")
  (check-equal? '("remote.origin.push: ") (asked))
  (check-equal? "refs/heads/main:refs/heads/main" (config "remote.origin.push"))
  (answer! "")
  (press! "S")
  (asked)
  (check-equal? #f (config "remote.origin.push"))
  (press! "h")
  (test-runner:wait-until (lambda () (equal? "create" (config "remote.origin.followRemoteHEAD"))))
  (press! "C-g"))

(test "M C asks which remote and shows its configuration menu"
  (answer! "fork")
  (menu-shows! "M C" "Configure fork")
  (check-equal? '("Configure remote (default origin): ") (asked))
  (press! "C-g"))

(test "with git-remotes:prefer-push-default? the push menu's p names pushDefault"
  (git! "repo" "checkout" "-q" "-b" "lonely")
  (options:set! git-remotes:prefer-push-default? #t)
  (press! "P")
  (test-runner:wait-until (lambda () (equal? '("p" "pushDefault, setting that") (cadr (list-ref (transient-test:menu) 2)))))
  (press! "C-g")
  (options:unset! git-remotes:prefer-push-default?)
  (git! "repo" "checkout" "-q" "main"))

(test "with git-remotes:pull-or-fetch? the pull menu offers fetching too"
  (options:set! git-remotes:pull-or-fetch? #t)
  (press! "F")
  (test-runner:wait-until (lambda () (let ([m (transient-test:menu)]) (and m (> (length m) 5)))))
  (check-equal? '(("Fetch from" ("f" "remotes") ("F" "remotes and prune")) ("Fetch" ("o" "another branch") ("s" "explicit refspec")))
                (list (list-ref (transient-test:menu) 3) (list-ref (transient-test:menu) 4)))
  (press! "C-g")
  (options:unset! git-remotes:pull-or-fetch?))

(test "after b C topic, the pull menu of main shows and sets branch.main.rebase, not topic's"
  (git! "repo" "config" "--unset" "branch.main.rebase")
  (answer! "topic")
  (menu-shows! "b C" "Configure topic")
  (asked)
  (press! "C-g")
  (press! "F")
  (test-runner:wait-until (lambda () (member '("r" "branch.main.rebase") (apply append (map cdr (filter pair? (cdr (or (transient-test:menu) '(#f)))))))))
  (press! "r")
  (test-runner:wait-until (lambda () (equal? "true" (config "branch.main.rebase"))))
  (check-equal? #f (config "branch.topic.rebase"))
  (press! "C-g")
  (git! "repo" "config" "--unset" "branch.main.rebase"))

(test "f u with no remote says the current remote could not be determined, and the menu leaves it out"
  (git! "" "init" "-q" "-b" "main" "lone")
  (git! "lone" "-c" "user.name=s" "-c" "user.email=s@x" "commit" "-q" "--allow-empty" "-m" "one")
  (git-status:show (git:find-repository (git-status-test:path "lone")))
  (git-status-test:settle!)
  (press! "f")
  (test-runner:wait-until (lambda () (let ([m (transient-test:menu)]) (and m (equal? '("Fetch from" ("p" "pushRemote, setting that") ("e" "elsewhere") ("a" "all remotes")) (list-ref m 2))))))
  (press! "C-g")
  (check-equal? '((git-remotes:fetch-from-upstream "The \"current\" remote could not be determined"))
                (git-status-test:reports-during
                  (lambda () (views:call-with-view (layout:selected-view) (lambda () (commands:run git-remotes:fetch-from-upstream '())))))))

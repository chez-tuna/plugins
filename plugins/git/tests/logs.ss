(import (tuna) (test) (test-runner) (diff) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(define (out . arguments) (utf8->string (apply git! "repo" arguments)))

(define (trimmed s) (substring s 0 (fx- (string-length s) 1)))

(define (hash revision) (trimmed (out "rev-parse" revision)))

(git-test/repositories:sample! "repo")

(git-test/repositories:history! "repo" 12)

(define repo (git:find-repository (git-test/repositories:path "repo")))

(define (subjects entries) (map (lambda (e) (git:commit-subject (git:log-entry-commit e))) entries))

(test "git:log gives a log's commits in git's order, each with its parents, full ref names, author and times, and no body"
  (let ([entries (git:log repo '("develop") '("--topo-order" "--decorate=full") '())])
    (check-equal? '("Merge branch 'feature' into develop" "Rename f.txt to feature.txt" "Feature two" "Feature one" "Develop work"
                    "Second commit" "First commit")
                  (subjects entries))
    (let ([merge (git:log-entry-commit (car entries))])
      (check-equal? (list (hash "develop~1") (hash "feature")) (git:commit-parents merge))
      (check-equal? '("refs/heads/develop") (git:commit-refs merge))
      (check-equal? '("Tuna" 1780660800 1780660800) (list (git:commit-author merge) (git:commit-author-time merge) (git:commit-committer-time merge))))
    (check-equal? '(#f #f) (list (git:log-entry-header (car entries)) (git:log-entry-files (car entries))))))

(test "a log with no commits is empty"
  (check-equal? '() (git:log repo '("main..main") '() '())))

(test "-n limits the log; --reverse reverses it"
  (check-equal? '("Merge branch 'feature' into develop" "Develop work") (subjects (git:log repo '("develop") '("-n2") '())))
  (check-equal? "First commit" (car (subjects (git:log repo '("develop") '("--topo-order" "--reverse") '())))))

(test "with files, each commit's parents are its shown ancestors, which git:real-parents tells from its real ones"
  (let* ([entries (git:log repo '("develop") '("--topo-order") '("feature.txt" "f.txt"))]
         [commits (map git:log-entry-commit entries)])
    (check-equal? '("Rename f.txt to feature.txt" "Feature two" "Feature one") (subjects entries))
    (check-equal? '() (git:commit-parents (car (reverse commits))))
    (let ([real (git:real-parents repo (map git:commit-name commits))])
      (check-equal? (list (hash "main")) (hashtable-ref real (git:commit-name (car (reverse commits))) #f))
      (check-equal? (list (hash "feature~1")) (hashtable-ref real (hash "feature") #f)))))

(test "--follow keeps a renamed file's history and its commits' real parents"
  (let ([commits (map git:log-entry-commit (git:log repo '("develop") '("--follow") '("feature.txt")))])
    (check-equal? '("Rename f.txt to feature.txt" "Feature two" "Feature one") (map git:commit-subject commits))
    (check-equal? (list (hash "main")) (git:commit-parents (car (reverse commits))))))

(test "--patch and --stat read each commit's diff as files; ++header= reads its headers in the format given"
  (let ([entry (car (git:log repo '("feature") '("-n1" "--patch") '()))])
    (check-equal? '(("feature.txt" renamed)) (map (lambda (f) (list (diff:file-path f) (diff:file-status f))) (git:log-entry-files entry))))
  (let ([entries (git:log repo '("feature") '("-n2" "--stat") '())])
    (check-equal? '(("feature.txt") ("f.txt")) (map (lambda (e) (map diff:file-path (git:log-entry-files e))) entries)))
  (let ([entry (car (git:log repo '("feature") '("-n1" "++header=%+b%+N\nAuthor:    %aN <%aE>") '()))])
    (check-equal? "\nAuthor:    Tuna <tuna@example.org>" (git:log-entry-header entry))))

(test "++signature reads each commit's %G? letter; git never gets --show-signature"
  (check-equal? #\N (git:commit-signature (git:log-entry-commit (car (git:log repo '("main") '("-n1" "++signature") '()))))))

(test "a file filter may be a glob, as git:log leaves out --literal-pathspecs"
  (check-equal? '("Rename f.txt to feature.txt") (subjects (git:log repo '("develop") '() '("feat*")))))

(test "a log git refuses raises with git's message"
  (check-raises (lambda (c) (and (git:failed-condition? c) (string=? "bad revision 'nosuch'" (condition-message c))))
                (git:log repo '("nosuch") '() '())))

(test "git:ref-facts gives every ref's target, upstream and symbolic target, the tags and the current branch, from one read"
  (git! "repo" "remote" "set-head" "origin" "main")
  (git! "repo" "tag" "v1" "main~1")
  (let ([facts (git:ref-facts repo)])
    (check-equal? (hash "feature") (git:ref-facts-target facts "refs/heads/feature"))
    (check-equal? "refs/remotes/origin/feature" (git:ref-facts-upstream facts "refs/heads/feature"))
    (check-equal? #f (git:ref-facts-upstream facts "refs/heads/develop"))
    (check-equal? "refs/remotes/origin/main" (git:ref-facts-symbolic-target facts "refs/remotes/origin/HEAD"))
    (check-equal? '("v1") (git:ref-facts-tags facts))
    (check-equal? "refs/heads/main" (git:ref-facts-current facts))))

(test "a branch's push branch is REMOTE/NAME only where branch.NAME.pushRemote or remote.pushDefault names REMOTE, not git's @{push}"
  (let ([facts (git:ref-facts repo)])
    (check-equal? '(#f #f) (list (git:ref-facts-push-branch facts "refs/heads/main") (git:ref-facts-push-branch facts "refs/heads/feature"))))
  (git! "repo" "config" "branch.feature.pushRemote" "fork")
  (let ([facts (git:ref-facts repo)])
    (check-equal? '(#f "refs/remotes/fork/feature")
                  (list (git:ref-facts-push-branch facts "refs/heads/main") (git:ref-facts-push-branch facts "refs/heads/feature"))))
  (git! "repo" "config" "remote.pushDefault" "origin")
  (let ([facts (git:ref-facts repo)])
    (check-equal? '("refs/remotes/origin/main" "refs/remotes/fork/feature")
                  (list (git:ref-facts-push-branch facts "refs/heads/main") (git:ref-facts-push-branch facts "refs/heads/feature"))))
  (git! "repo" "config" "--unset" "remote.pushDefault")
  (git! "repo" "config" "--unset" "branch.feature.pushRemote"))

(test "git:reflog gives a ref's entries newest first: hash, author, time, index and subject, at most the limit"
  (let ([entries (git:reflog repo "refs/heads/feature" 10)])
    (check-equal? '((0 "commit: Rename f.txt to feature.txt") (1 "commit: Feature two") (2 "commit: Feature one") (3 "branch: Created from main"))
                  (map (lambda (e) (list (git:reflog-entry-index e) (git:reflog-entry-subject e))) entries))
    (check-equal? (trimmed (out "rev-parse" "--short" "feature")) (git:reflog-entry-name (car entries)))
    (check-equal? '("Tuna" 1780488000) (list (git:reflog-entry-author (car entries)) (git:reflog-entry-time (car entries)))))
  (check-equal? 2 (length (git:reflog repo "refs/heads/feature" 2))))

(test "git:cherries gives the commits of head that upstream lacks, merges left out, newest first, + or an equivalent's -, with author and committer time"
  (let ([cs (git:cherries repo "main" "develop")])
    (check-equal? '((#f "Develop work") (#f "Rename f.txt to feature.txt") (#f "Feature two") (#f "Feature one"))
                  (map (lambda (c) (list (git:cherry-equivalent? c) (git:cherry-subject c))) cs))
    (check-equal? (list (trimmed (out "rev-parse" "--short" "develop~1")) "Tuna" 1780574400)
                  (let ([c (car cs)]) (list (git:cherry-name c) (git:cherry-author c) (git:cherry-time c)))))
  (git! "repo" "branch" "picked" "main")
  (git! "repo" "-c" "user.name=Tuna" "-c" "user.email=tuna@example.org" "update-ref" "refs/heads/picked"
        (trimmed (out "-c" "user.name=Tuna" "-c" "user.email=tuna@example.org" "commit-tree" "develop~1^{tree}" "-p" "main" "-m" "Develop work again")))
  (check-equal? '(#t) (map git:cherry-equivalent? (git:cherries repo "picked" "develop~1")))
  (check-equal? '() (git:cherries repo "develop" "feature")))

(test "git:shortstats gives each commit's insertions, deletions and files changed from one git run"
  (let ([stats (git:shortstats repo (list (hash "feature~1") (hash "develop~1")))])
    (check-equal? '((1 0 1) (1 0 1)) (list (hashtable-ref stats (hash "feature~1") #f) (hashtable-ref stats (hash "develop~1") #f))))
  (check-equal? 0 (hashtable-size (git:shortstats repo '()))))

(test "git:shortlog gives git shortlog's output"
  (check-equal? "     7\tTuna\n" (git:shortlog repo '("-n" "-s") "develop")))

(test "a branch carries its tip's committer and committer time"
  (let ([b (find (lambda (b) (string=? "feature" (git:branch-name b))) (git:branches repo "refs/heads"))])
    (check-equal? '("Tuna" 1780488000) (list (git:branch-committer b) (git:branch-committer-time b)))))

(test "git:resolve-commit gives a revision's commit, or #f; git:summary its subject, or #f"
  (check-equal? (hash "feature") (git:resolve-commit repo "feature"))
  (check-equal? #f (git:resolve-commit repo "nosuch"))
  (check-equal? "Feature two" (git:summary repo "feature~1"))
  (check-equal? #f (git:summary repo "nosuch")))

(test "git:head-branch reads the current branch from the HEAD file, #f when detached"
  (check-equal? "main" (git:head-branch repo))
  (git! "repo" "checkout" "-q" "--detach")
  (check-equal? #f (git:head-branch repo))
  (git! "repo" "checkout" "-q" "main"))

(test "a tag carries its commit's committer and committer time, through an annotated tag too"
  (git! "repo" "tag" "-a" "-m" "Annotated" "v2" "feature")
  (let ([t (find (lambda (t) (string=? "v2" (git:tag-name t))) (git:tags repo))])
    (check-equal? '("Tuna" 1780488000 "Annotated") (list (git:tag-committer t) (git:tag-committer-time t) (git:tag-subject t)))))

(test "git:quote-pattern quotes what an extended regular expression gives a meaning"
  (check-equal? "a\\.b\\(c\\)\\*\\[d\\]\\^\\$" (git:quote-pattern "a.b(c)*[d]^$"))
  (check-equal? (hash "feature~1") (git:resolve-commit repo (string-append "feature^{/^" (git:quote-pattern "Feature two") "}"))))

(test "git:boundary gives the commits a range leaves out whose children it holds"
  (check-equal? (list (hash "feature~2")) (git:boundary repo '("feature~2..feature") '()))
  (check-equal? '() (git:boundary repo '("feature") '())))

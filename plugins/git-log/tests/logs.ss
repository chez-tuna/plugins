(import (tuna) (test) (test-user) (test-runner) (commands) (editing) (options) (buffers) (views) (layout) (modes) (ui) (status-line) (git) (git-mode)
        (git-diff) (git-status) (git-log) (transient-test) (git-log-test) (git-status-test))

(define repo (git-log-test:repository! "repo" 3))

(define status-view (git-status-test:view))

(define (back-to-status!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(define (subjects) (map (lambda (r) (let loop ([words (git-log-test:rows)]) r)) (git-log-test:rows)))

(define (h r) (git-log-test:hash "repo" r))

(define (log-arguments-during keys)
  (let* ([seen '()] [note (lambda (next repository revisions arguments files) (set! seen (cons (list revisions arguments files) seen)) (next repository revisions arguments files))])
    (advice-add! git:log note)
    (git-status-test:press! keys)
    (advice-remove! git:log note)
    (reverse seen)))

(define (messages-during keys) (map condition-message (test-runner:reports-during (lambda () (git-status-test:press! keys)))))

(define (segments) (map test-user:element-text (test-user:elements (test-user:screen) "status-line-segment")))

(test "l l shows the current branch's log in *git-log: NAME*, in the view of the Git buffer it came from"
  (git-status-test:press! "l l")
  (check-equal? "*git-log: repo*" (git-log-test:shown))
  (check (eq? status-view (git-status-test:view)))
  (check-equal? '(git-log:mode git-mode:mode ui:section-mode modes:special) (modes:ancestry (modes:major-mode (views:buffer status-view))))
  (check-equal? (list (h "main") (h "main~1") (h "main~2")) (git-log-test:row-values)))

(test "the log is read with --use-mailmap, --decorate=full, --topo-order while the graph is drawn and no order set; --graph and --color stay Tuna's"
  (back-to-status!)
  (let ([seen (log-arguments-during "l l")])
    (check-equal? '(("main") ("--use-mailmap" "--topo-order" "-n256" "--decorate=full") ()) (car seen))))

(test "the status line says Commits in REVS, in reverse, touching FILES"
  (check (member "Commits in main" (segments)))
  (back-to-status!)
  (git-log-test:answer! "feature.txt,f.txt")
  (git-status-test:press! "l - r - -")
  (git-log-test:answer! "develop")
  (git-status-test:press! "o")
  (check (member "Commits in develop in reverse touching feature.txt f.txt" (segments))))

(test "l o asks Log rev,s, its default the branch at point; several answers separated by , or a space; ranges"
  (back-to-status!)
  (git-status-test:go-to! "Head:     main")
  (git-status-test:go-to! "main")
  (git-log-test:take-asked!)
  (git-log-test:answer! "")
  (git-status-test:press! "l o")
  (check-equal? '("Log rev,s (default main): ") (git-log-test:take-asked!))
  (check (member "Commits in main" (segments)))
  (git-log-test:answer! "feature,develop main..develop")
  (git-status-test:press! "l o")
  (check (member "Commits in feature develop main..develop" (segments))))

(test "git-log:head shows the log of HEAD"
  (views:call-with-view (git-status-test:view) (lambda () (commands:run git-log:head (git-log:arguments))))
  (git-status-test:settle!)
  (check (member "Commits in HEAD" (segments))))

(test "l u shows the current branch with its upstream; detached, the previous branch with its upstream, without HEAD"
  (back-to-status!)
  (git-status-test:press! "l u")
  (check (member "Commits in main origin/main" (segments)))
  (git-log-test:git! "repo" "checkout" "-q" "feature")
  (git-log-test:git! "repo" "checkout" "-q" "--detach")
  (back-to-status!)
  (git-status-test:press! "l u")
  (check (member "Commits in feature origin/feature" (segments)))
  (git-log-test:git! "repo" "checkout" "-q" "main"))

(test "l u with a push remote shows the push branch too, between the branch and its upstream"
  (git-log-test:git! "repo" "checkout" "-q" "feature")
  (git-log-test:git! "repo" "config" "branch.feature.pushRemote" "origin")
  (back-to-status!)
  (git-status-test:press! "l u")
  (check (member "Commits in feature origin/feature origin/feature" (segments)))
  (git-log-test:git! "repo" "config" "--unset" "branch.feature.pushRemote")
  (git-log-test:git! "repo" "checkout" "-q" "main"))

(test "l L, l b and l a show every local branch, every branch and every ref, with HEAD when detached"
  (back-to-status!)
  (git-status-test:press! "l L")
  (check (member "Commits in --branches" (segments)))
  (git-status-test:press! "l b")
  (check (member "Commits in --branches --remotes" (segments)))
  (git-status-test:press! "l a")
  (check (member "Commits in --all" (segments)))
  (git-log-test:git! "repo" "checkout" "-q" "--detach")
  (git-status-test:press! "l L")
  (check (member "Commits in HEAD --branches" (segments)))
  (git-log-test:git! "repo" "checkout" "-q" "main"))

(test "--follow, -G and -S drop the graph, and so does --reverse; --follow goes only with one file"
  (back-to-status!)
  (git-log-test:answer! "f.txt")
  (git-status-test:press! "l - f - -")
  (git-log-test:answer! "develop")
  (let ([seen (log-arguments-during "o")])
    (check (member "--follow" (cadr (car seen))))
    (check (not (member "--topo-order" (cadr (car seen))))))
  (check-equal? '() (git-log-test:graph-rows))
  (back-to-status!)
  (git-log-test:answer! "f.txt,feature.txt")
  (git-status-test:press! "l - f - -")
  (git-log-test:answer! "develop")
  (let ([seen (log-arguments-during "o")])
    (check (not (member "--follow" (cadr (car seen))))))
  (back-to-status!)
  (git-status-test:press! "l - r l")
  (check-equal? '() (git-log-test:graph-rows)))

(test "l with -- feature.txt and -f, o develop, shows the commits that touched the file under either name, newest first, no graph"
  (back-to-status!)
  (git-log-test:answer! "feature.txt")
  (git-status-test:press! "l - f - -")
  (git-log-test:answer! "develop")
  (git-status-test:press! "o")
  (check-equal? (list (h "feature") (h "feature~1") (h "feature~2")) (git-log-test:row-values))
  (check (member "Commits in develop touching feature.txt" (segments))))

(test "=S with no -n, or -n above git-log:signatures-limit, drops the signatures and says so; else reads %G?, never --show-signature"
  (back-to-status!)
  (git-status-test:take-said!)
  (git-status-test:press! "l - n")
  (git-log-test:answer! "300")
  (git-status-test:press! "- n = S l")
  (check (member "Dropping --show-signature because -n is larger than git-log:signatures-limit" (git-status-test:take-said!)))
  (back-to-status!)
  (git-status-test:press! "l - n = S")
  (let ([seen (log-arguments-during "l")])
    (check (member "Dropping --show-signature because -n isn't set (see git-log:signatures-limit)" (git-status-test:take-said!)))
    (check (not (member "++signature" (cadr (car seen))))))
  (back-to-status!)
  (let ([seen (log-arguments-during "l = S l")])
    (check (member "++signature" (cadr (car seen))))
    (check (not (member "--show-signature" (cadr (car seen)))))))

(test "a log starts with point on the commit that was at point in the Git buffer it came from"
  (back-to-status!)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(unpushed . "@{upstream}")))
  (git-status-test:go-to-in! "Second commit" '(unpushed . "@{upstream}"))
  (git-status-test:press! "l l")
  (check-equal? (h "main~1") (ui:section-value (ui:section-at (git-status-test:view)))))

(test "a second log command reuses the buffer; C-c C-b shows the log before with its arguments and point"
  (git-status-test:press! "C-n")
  (let ([at (ui:section-value (ui:section-at (git-status-test:view)))])
    (back-to-status!)
    (git-log-test:answer! "2" "develop")
    (git-status-test:press! "l - n")
    (git-status-test:press! "- n o")
    (check-equal? 2 (length (git-log-test:row-values)))
    (git-status-test:press! "C-c C-b")
    (check (member "Commits in main" (segments)))
    (check-equal? at (ui:section-value (ui:section-at (git-status-test:view))))
    (check-equal? 3 (length (git-log-test:row-values)))))

(test "a log git refuses shows git's error line, and the command log has the command"
  (back-to-status!)
  (git-log-test:answer! "nosuch")
  (git-status-test:press! "l o")
  (check-equal? "fatal: bad revision 'nosuch'" (car (git-log-test:rows)))
  (check (exists (lambda (c) (member "nosuch" (git:command-arguments c))) (git:commands repo))))

(test "L b locks the log, renamed for its revisions, and the next log command makes another buffer"
  (back-to-status!)
  (git-status-test:press! "l l")
  (git-status-test:press! "L b")
  (check-equal? "*git-log: repo*<main>" (git-log-test:shown))
  (back-to-status!)
  (git-status-test:press! "l l")
  (check-equal? "*git-log: repo*" (git-log-test:shown)))

(import (tuna) (test) (test-user) (test-runner) (repeat) (keys) (hooks) (options) (modes) (buffers) (document) (views) (layout) (ui) (git)
        (git-mode) (git-status) (git-status-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define repo (git-status-test:fresh! "repo"))

(git-test/repositories:history! "repo" 3)

(git! "repo" "remote" "set-head" "origin" "main")

(define (facts) (git:ref-facts repo))

(define (text-of content)
  (apply string-append (map (lambda (c) (if (string? c) c (text-of (cddr c)))) content)))

;; Each label as its text and kind.
(define (labels refs)
  (map (lambda (d) (list (text-of (cddr d)) (cdr (assq 'kind (cadr d))))) (git-mode:ref-labels (facts) refs)))

(test "labels come in Magit's order: the current branch, its upstream, tags, other local branches, remote branches, other refs"
  (check-equal? '(("main" current) ("origin/main" upstream) ("v1" tag) ("feature" local) ("fork/x" remote) ("refs/stash" other))
                (begin
                  (git! "repo" "tag" "v1" "HEAD")
                  (labels '("refs/remotes/fork/x" "refs/stash" "refs/heads/feature" "refs/tags/v1" "refs/remotes/origin/main" "refs/heads/main")))))

(test "a branch in step with its upstream and no push remote configured keeps two labels, as git's @{push} is no push branch"
  (check-equal? '(("feature" local) ("origin/feature" remote)) (labels '("refs/heads/feature" "refs/remotes/origin/feature"))))

(test "a branch and its push branch at one commit are one label R/NAME, the remote part in the remote face"
  (git! "repo" "config" "remote.pushDefault" "origin")
  (check-equal? '(("origin/feature" local)) (labels '("refs/heads/feature" "refs/remotes/origin/feature")))
  (check-equal? '(("origin/main" current)) (labels '("refs/heads/main" "refs/remotes/origin/main")))
  (let ([label (car (git-mode:ref-labels (facts) '("refs/heads/feature" "refs/remotes/origin/feature")))])
    (check-equal? '("refs/heads/feature" "origin/") (list (cdr (assq 'ref (cadr label))) (caddr (caddr label)))))
  (git! "repo" "config" "--unset" "remote.pushDefault"))

(test "a remote's HEAD is left out and its default branch is drawn as such"
  (check-equal? '(("origin/main" remote-head)) (begin (git! "repo" "checkout" "-q" "--detach") (labels '("refs/remotes/origin/HEAD" "refs/remotes/origin/main")))))

(test "a detached HEAD is @, first"
  (check-equal? '(("@" head) ("main" local)) (labels '("refs/heads/main" "HEAD")))
  (git! "repo" "checkout" "-q" "main"))

(test "a branch named as a tag is written heads/NAME, a remote one remotes/NAME"
  (git! "repo" "tag" "feature" "feature")
  (check-equal? '(("feature" tag) ("heads/feature" local)) (labels '("refs/heads/feature" "refs/tags/feature")))
  (git! "repo" "tag" "origin/feature" "feature")
  (check-equal? '(("remotes/origin/feature" remote)) (labels '("refs/remotes/origin/feature")))
  (git! "repo" "tag" "-d" "feature" "origin/feature"))

(test "an upstream that is a local branch is the upstream label, after the current branch"
  (git! "repo" "branch" "-q" "--set-upstream-to=feature" "main")
  (check-equal? '(("main" current) ("feature" upstream)) (labels '("refs/heads/feature" "refs/heads/main")))
  (git! "repo" "branch" "-q" "--set-upstream-to=origin/main" "main"))

(test "the labels of one refresh come from one read of the refs, whatever the number of rows"
  (let* ([reads 0] [count (lambda (next repository) (set! reads (+ reads 1)) (next repository))])
    (advice-add! git:ref-facts count)
    (git-mode:refresh-repository repo)
    (git-status-test:settle!)
    (advice-remove! git:ref-facts count)
    (check-equal? 1 reads)))

(define (at-point types) (views:call-with-view (git-status-test:view) (lambda () (git-mode:value-at-point types))))

(test "on a branch label git-mode:value-at-point gives its branch for branch, on a tag label its tag for tag"
  (git! "repo" "tag" "v2" "HEAD~1")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Head:     main")
  (git-status-test:go-to! "main")
  (check-equal? '("main" #f) (list (at-point '(branch)) (at-point '(tag))))
  (git-status-test:go-to! "origin/main")
  (check-equal? "origin/main" (at-point '(branch))))

(test "C-c C-r moves to the next label; n, r and p then go on forward, forward and back, and C-r stays its own command; at the end it says No more references"
  (views:set-point! (git-status-test:view) 0)
  (git-status-test:press! "C-c C-r")
  (check-equal? "main" (substring (git-status-test:point-line) 10 14))
  (check-equal? "main" (at-point '(branch)))
  (git-status-test:press! "n")
  (check-equal? "origin/main" (at-point '(branch)))
  (git-status-test:press! "p")
  (check-equal? "main" (at-point '(branch)))
  (git-status-test:press! "r")
  (check-equal? "origin/main" (at-point '(branch)))
  (check-equal? '("n" "r" "p") (map car (keys:bindings git-mode:reference-repeat-keymap)))
  (check (memq git-mode:reference-repeat-keymap (keys:active-keymaps (test-user:client))))
  (check (not (eq? git-mode:next-reference (keys:lookup (test-user:client) "C-r"))))
  (views:set-point! (git-status-test:view) (document:length (buffers:document (views:buffer (git-status-test:view)))))
  (git-status-test:take-said!)
  (git-status-test:press! "C-c C-r")
  (check-equal? '("No more references") (git-status-test:take-said!)))

(import (tuna) (test) (test-user) (test-runner) (hooks) (modes) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-diff)
        (git-apply) (git-stash) (status-line-test) (transient-test) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(define git! git-test/repositories:git!)

(git! "repo" "stash" "push" "-q" "-u" "-m" "Stashed work")
(git-mode:refresh-repository repo)
(git-status-test:settle!)

(define status-view (git-status-test:view))

(define (back!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(test "RET on a stash row shows *git-stash: NAME*, selected: Unstaged, Staged and Untracked files, each of file sections; the status line names the stash"
  (ui:show-section! status-view (git-status-test:section '(stashes . "refs/stash")))
  (git-status-test:go-to! "stash@{0}")
  (git-status-test:press! "RET")
  (check-equal? "*git-stash: repo*" (git-status-test:shown-buffer))
  (check-equal? '(git-stash:mode git-diff:mode git-mode:mode ui:section-mode modes:special) (modes:ancestry git-stash:mode))
  (let ([lines (map (lambda (l) (if (and (> (string-length l) 0) (char=? #\… (string-ref l (- (string-length l) 1)))) (substring l 0 (- (string-length l) 1)) l))
                    (git-status-test:status))])
    (check-equal? '("Unstaged" "Staged" "Untracked files") (filter (lambda (l) (member l '("Unstaged" "Staged" "Untracked files"))) lines))
    (check (exists (lambda (l) (git-status-test:contains? l "a.py")) (cdr (member "Unstaged" lines))))
    (check (exists (lambda (l) (git-status-test:contains? l "b.txt")) (cdr (member "Staged" lines))))
    (check (exists (lambda (l) (git-status-test:contains? l "new.txt")) (cdr (member "Untracked files" lines)))))
  (check-equal? "Stash@{0} On main: Stashed work" (status-line-test:segment-text (git-status-test:view) "git-stash:heading")))

(test "its changes are committed ones: a applies a file of the stash to the working tree"
  (git-status-test:go-to! "a.py")
  (git-status-test:press! "a")
  (check-equal? " M a.py\n" (git-status-test:short "repo" "a.py")))

(test "d t shows a stash read; d d on a stash row shows it; d d on the Stashes heading shows the list"
  (back!)
  (git-branches-test:answer! "")
  (git-status-test:press! "d t")
  (check-equal? "*git-stash: repo*" (git-status-test:shown-buffer))
  (back!)
  (git-status-test:go-to! "stash@{0}")
  (git-status-test:press! "d d")
  (check-equal? "*git-stash: repo*" (git-status-test:shown-buffer))
  (back!)
  (git-status-test:go-to! "Stashes (")
  (git-status-test:press! "d d")
  (check-equal? "*git-stashes: repo*" (git-status-test:shown-buffer))
  (git-branches-test:take-asked!))

(test "z l, and RET on the Stashes heading, show the list in the view of the Git buffer; its rows are stash sections"
  (back!)
  (git-status-test:go-to! "Stashes (")
  (git-status-test:press! "RET")
  (check-equal? '("*git-stashes: repo*" #t) (list (git-status-test:shown-buffer) (eq? status-view (git-status-test:view))))
  (check-equal? '("Stashes" "stash@{0} On main: Stashed work") (git-status-test:status))
  (git-status-test:go-to! "stash@{0}")
  (let ([s (ui:section-at (git-status-test:view))]) (check-equal? '(stash "stash@{0}") (list (ui:section-type s) (ui:section-value s)))))

(test "SPC on a stash row shows the stash without selecting it"
  (back!)
  (git-status-test:go-to! "stash@{0}")
  (git-status-test:press! "SPC")
  (check-equal? "*git: repo*" (git-status-test:shown-buffer))
  (check (exists (lambda (v) (equal? "*git-stash: repo*" (buffers:name (views:buffer v)))) (layout:views))))

(test "an entry of git-stash:sections adds sections to the stash buffer, after the built-in ones"
  (let ([entry (lambda (repository stash) (list (ui:section '((type . note) (value . #f)) (string-append "Note on " stash))))])
    (hooks:add! git-stash:sections entry 50)
    (git-status-test:press! "z v")
    (hooks:remove! git-stash:sections entry)
    (check-equal? "Note on stash@{0}" (car (reverse (git-status-test:status))))))

(import (tuna) (test) (test-user) (test-runner) (hooks) (options) (modes) (buffers) (views) (layout) (layout-split) (ui) (git) (git-mode)
        (git-status) (git-diff) (git-branches) (transient-test) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-branches-test:refs! "repo"))

(define git! git-test/repositories:git!)

(define status-view (git-status-test:view))

(define (short name) (substring (git-branches-test:out "repo" "rev-parse" "--short" name) 0 7))

(define (urls) (string-append (git-status-test:path "repo") "/../origin-repo.git"))

(define (show-refs!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:press! "y"))

(define (refs) (git-status-test:status))

(define (go-to-row! text) (git-status-test:go-to! text))

(define (cherries-of! text)
  (go-to-row! text)
  (git-status-test:press! "TAB")
  (test-runner:wait-until (lambda () (not (member "…" (refs)))))
  (git-status-test:settle!))

(test "y shows *git-refs: NAME* in the view of the Git buffer it was called from, selected, comparing the refs with HEAD"
  (show-refs!)
  (check-equal? '("*git-refs: repo*" #t git-branches:refs-mode)
                (list (git-status-test:shown-buffer) (eq? status-view (git-status-test:view)) (modes:major-mode (views:buffer status-view))))
  (check-equal? '(git-branches:refs-mode git-mode:mode ui:section-mode modes:special) (modes:ancestry git-branches:refs-mode)))

(test "the buffer lists the local branches, each remote's branches, then the tags, each list ending in a blank line, every row hidden"
  (check-equal?
    (list "Branches (3)" "@ main             origin/main long" "  merged           First commit" "  topic            origin/topic Topic commit"
          "Remote fork (../fork-repo.git) (2)" "  main             First commit" "  topic            Topic commit"
          "Remote origin (../origin-repo.git) (2)" "  main             First commit" "  topic            Topic commit"
          "Tags (2)" "  v1.0             Version 1.0" "  v1.1             long")
    (map (lambda (l) (if (and (> (string-length l) 0) (char=? (string-ref l (- (string-length l) 1)) #\…)) (substring l 0 (- (string-length l) 1)) l))
         (refs))))

(test "a row is a section of git-mode's kinds: branch, tag or remote, its value the ref"
  (go-to-row! "merged")
  (let ([s (ui:section-at (git-status-test:view))]) (check-equal? '(branch "merged") (list (ui:section-type s) (ui:section-value s))))
  (go-to-row! "Remote fork")
  (let ([s (ui:section-at (git-status-test:view))]) (check-equal? '(remote "fork") (list (ui:section-type s) (ui:section-value s))))
  (go-to-row! "v1.0  ")
  (let ([s (ui:section-at (git-status-test:view))]) (check-equal? '(tag "v1.0") (list (ui:section-type s) (ui:section-value s)))))

(test "TAB on a branch row shows its cherries against the focus, read when shown; with none the echo area says so"
  (cherries-of! "topic            origin")
  (check (member (string-append "+ " (short "topic") " Topic commit") (refs)))
  (git-status-test:take-said!)
  (go-to-row! "merged ")
  (git-status-test:press! "TAB")
  (test-runner:wait-until (lambda () (member "No cherries for merged" (git-status-test:take-said!)))))

(test "RET on a branch row shows its commit buffer; on a remote heading there is nothing to visit"
  (go-to-row! "topic            origin")
  (git-status-test:press! "RET")
  (check-equal? "*git-revision: repo*" (git-status-test:shown-buffer))
  (layout:select! status-view)
  (go-to-row! "Remote fork")
  (check-equal? '((git-mode:visit-thing "There is no thing at point that could be visited")) (git-status-test:press-reporting! "RET")))

(test "k on a branch row deletes it, its name the default; R renames it"
  (go-to-row! "merged ")
  (git-branches-test:answer! "")
  (git-status-test:press! "k")
  (check-equal? '("Delete branch (default merged): ") (git-branches-test:take-asked!))
  (check (not (member "merged" (git-branches-test:branches "repo"))))
  (go-to-row! "topic            origin")
  (git-branches-test:answer! "" "topic3")
  (git-status-test:press! "R")
  (check-equal? '("Rename branch (default topic): " "Rename branch 'topic' to: ") (git-branches-test:take-asked!))
  (check (member "topic3" (git-branches-test:branches "repo"))))

(test "y in the refs buffer shows its menu; o compares the refs with another branch, marked *"
  (git-status-test:press! "y")
  (check-equal? '("Actions" ("y" "Show refs, comparing them with HEAD") ("c" "Show refs, comparing them with current branch")
                  ("o" "Show refs, comparing them with other branch") ("r" "Change the commit counts shown"))
                (list-ref (transient-test:menu) 2))
  (git-branches-test:answer! "")
  (git-status-test:press! "o")
  (check-equal? '("Compare with (default topic3): ") (git-branches-test:take-asked!))
  (check (member "* topic3           origin/topic Topic commit…" (refs)))
  (check (member "  main             origin/main long…" (refs))))

(test "C-y asks which rows show their count against the focus; a shows every row's"
  (git-branches-test:answer! "a")
  (git-status-test:press! "C-y")
  (check-equal? '("Show commit counts for ") (git-branches-test:take-asked!))
  (check (member "   = * topic3           origin/topic Topic commit…" (refs)))
  (check (member "  1>   v1.0             Version 1.0…" (refs))))

(test "the menu's arguments pass to every list: --merged keeps only the refs merged into HEAD"
  (git-status-test:press! "y")
  (git-status-test:press! "- m y")
  (check-equal? #f (member "   = * topic3           origin/topic Topic commit…" (refs)))
  (check (exists (lambda (l) (git-status-test:contains? l "@ main")) (refs))))

(test "a ref an entry of git-branches:refs-shown? refuses is not listed"
  (let ([no-tags (lambda (name) (not (and (> (string-length name) 10) (string=? "refs/tags/" (substring name 0 10)))))])
    (hooks:add! git-branches:refs-shown? no-tags)
    (git-status-test:press! "g")
    (hooks:remove! git-branches:refs-shown? no-tags)
    (check (not (member "Tags (2)" (refs))))))

(test "a branch's description shows in bold in place of its subject when git-branches:refs-descriptions? is on, and the current branch's heads the buffer"
  (git! "repo" "config" "branch.main.description" "The main line\nSecond line")
  (options:set! git-branches:refs-descriptions? #t)
  (git-status-test:press! "y y")
  (options:unset! git-branches:refs-descriptions?)
  (check-equal? "main: The main line" (car (refs)))
  (check (exists (lambda (l) (and (git-status-test:contains? l "@ main") (git-status-test:contains? l "The main line"))) (refs))))

(test "after a failed command the buffer starts with GitError!"
  (git-mode:start repo '("fetch" "nowhere") (lambda (c) (void)))
  (git-status-test:settle!)
  (check-equal? "GitError! " (substring (car (refs)) 0 10)))

(test "q shows the buffer the view showed before"
  (git-status-test:press! "q")
  (check-equal? "*git: repo*" (git-status-test:shown-buffer)))

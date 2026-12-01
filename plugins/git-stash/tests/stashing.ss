(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status)
        (git-stash) (transient-test) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(define git! git-test/repositories:git!)

(define (out . arguments) (apply git-status-test:git-out "repo" arguments))

(define (short) (git-status-test:short "repo"))

(define (stashes) (map (lambda (s) (string-append (git:stash-name s) " " (git:stash-subject s))) (git:stashes repo)))

(define (summary) (string-append "main: " (substring (out "log" "-1" "--format=%h %s") 0 (- (string-length (out "log" "-1" "--format=%h %s")) 1))))

(define (asked) (git-branches-test:take-asked!))

(define answer! git-branches-test:answer!)

(define (press! keys) (git-status-test:press! keys))

(define before (short))

(test "z shows the stash menu"
  (press! "z")
  (check-equal? '("Stash" ("Arguments" ("- u" "Also save untracked files" "--include-untracked") ("- a" "Also save untracked and ignored files" "--all"))
                  ("Stash" ("z" "both") ("i" "index") ("w" "worktree") ("x" "keeping index"))
                  ("Snapshot" ("Z" "both") ("I" "index") ("W" "worktree"))
                  ("Use" ("a" "Apply") ("p" "Pop") ("k" "Drop")) ("Inspect" ("l" "List") ("v" "Show"))
                  ("Transform" ("b" "Branch") ("B" "Branch here")))
                (transient-test:menu))
  (press! "C-g"))

(test "Z in the menu stores a stash, WIP on the branch's summary, and changes no file"
  (press! "z Z")
  (check-equal? (list (string-append "stash@{0} WIP on " (summary))) (stashes))
  (check-equal? before (short)))

(test "z C-u Z stores the untracked files too and leaves them where they are"
  (press! "z C-u Z")
  (check (member "?? new.txt" (map (lambda (l) l) (let loop ([s (short)] [acc '()])
                                                   (let ([nl (let find ([i 0]) (cond [(fx= i (string-length s)) #f] [(char=? (string-ref s i) #\newline) i] [else (find (fx+ i 1))]))])
                                                     (if nl (loop (substring s (fx+ nl 1) (string-length s)) (cons (substring s 0 nl) acc)) acc))))))
  (check (git-status-test:contains? (out "ls-tree" "--name-only" "stash@{0}^3") "new.txt"))
  (check-equal? before (short))
  (git! "repo" "stash" "drop" "-q"))

(test "z z asks a message, its default the summary, stashes index and working tree, and resets both; untracked files stay"
  (answer! "")
  (press! "z z")
  (check-equal? '("Stash message (default: On…:…): ") (asked))
  (check-equal? (string-append "stash@{0} On " (summary)) (car (stashes)))
  (check-equal? "?? new.txt\n" (short))
  (check (member "Stashes (2)…" (git-status-test:status))))

(test "z z with nothing to stash says so"
  (answer! "nothing")
  (check-equal? '((git-stash:stash "No local changes to save")) (git-status-test:press-reporting! "z z"))
  (asked))

(test "a on a stash row applies it with no question, the index too, and the stash stays"
  (ui:show-section! (git-status-test:view) (git-status-test:section '(stashes . "refs/stash")))
  (git-status-test:go-to! "stash@{0}")
  (press! "a")
  (check-equal? before (short))
  (check-equal? 2 (length (stashes)))
  (check-equal? '() (asked)))

(test "z i stashes the staged changes alone, keeping the unstaged ones, even in a file that has both"
  (answer! "index only")
  (press! "z i")
  (asked)
  (check-equal? " M a.py\n M b.txt\n D gone.txt\n M long.txt\n?? new.txt\n" (short))
  (check-equal? "b.txt\n" (out "diff" "--name-only" "stash@{0}^" "stash@{0}"))
  (answer! "again")
  (check-equal? '((git-stash:stash-index "No staged changes to save")) (git-status-test:press-reporting! "z i"))
  (asked))

(test "z i where an unstaged change overlaps a staged one changes nothing and says so"
  (git-test/repositories:write-file! "repo/c.txt" "one\n")
  (git! "repo" "add" "c.txt")
  (git-test/repositories:write-file! "repo/c.txt" "two\n")
  (let ([now (short)] [count (length (stashes))])
    (answer! "overlap")
    (check-equal? '((git-stash:stash-index "Cannot stash the index alone: unstaged changes overlap it")) (git-status-test:press-reporting! "z i"))
    (asked)
    (check-equal? (list now count) (list (short) (length (stashes)))))
  (git! "repo" "rm" "-q" "-f" "c.txt"))

(test "z w stashes the unstaged changes and resets the working tree to the index, which stays"
  (git! "repo" "add" "a.py")
  (answer! "work")
  (press! "z w")
  (asked)
  (check-equal? "M  a.py\n?? new.txt\n" (short))
  (answer! "")
  (check-equal? '((git-stash:stash-worktree "No unstaged changes to save")) (git-status-test:press-reporting! "z w"))
  (asked))

(test "z x stashes both and resets the working tree to the index; C-u takes untracked files too, and cleans them"
  (answer! "keep")
  (press! "z C-u x")
  (asked)
  (check-equal? "M  a.py\n" (short))
  (check (git-status-test:contains? (out "ls-tree" "--name-only" "stash@{0}^3") "new.txt")))

(test "A asks Pop stash, applies it and drops it; k asks Drop stash and drops it, saying so"
  (git! "repo" "reset" "-q" "--hard")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(stashes . "refs/stash")))
  (git-status-test:go-to! "stash@{0}")
  (let ([count (length (stashes))])
    (answer! #t)
    (press! "A")
    (check-equal? '("Pop stash stash@{0} keep? ") (asked))
    (check-equal? (- count 1) (length (stashes)))
    (check (git-status-test:contains? (short) "new.txt")))
  (git! "repo" "reset" "-q" "--hard")
  (git! "repo" "clean" "-q" "-fd")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "stash@{0}")
  (let ([count (length (stashes))])
    (answer! #t)
    (git-status-test:take-said!)
    (press! "k")
    (check-equal? '("Drop stash stash@{0} work? ") (asked))
    (check-equal? (- count 1) (length (stashes)))
    (check-equal? "Deleted refs/stash@{0} (was " (substring (car (git-status-test:take-said!)) 0 28))))

(test "pop and drop ask nothing when git-mode:no-confirm holds them"
  (options:set! git-mode:no-confirm (list (git-mode:confirmation drop-stash)))
  (git-status-test:go-to! "stash@{0}")
  (let ([count (length (stashes))])
    (press! "k")
    (check-equal? '() (asked))
    (check-equal? (- count 1) (length (stashes))))
  (options:unset! git-mode:no-confirm))

(test "z a off a stash row asks which stash among them"
  (git-status-test:go-to! "Head:")
  (answer! "")
  (press! "z a")
  (check-equal? '("Apply stash (default stash@{0}): ") (asked))
  (git! "repo" "reset" "-q" "--hard")
  (git! "repo" "clean" "-q" "-fd"))

(test "z p and z k off a stash row ask only which stash, with no question after"
  (git-test/repositories:write-file! "repo/a.py" "popped\n")
  (git! "repo" "stash" "-q")
  (git-test/repositories:write-file! "repo/a.py" "dropped\n")
  (git! "repo" "stash" "-q")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Head:")
  (let ([count (length (stashes))])
    (answer! "")
    (press! "z p")
    (check-equal? '("Pop stash (default stash@{0}): ") (asked))
    (check-equal? "dropped\n" (call-with-input-file (git-status-test:path "repo/a.py") get-string-all))
    (git! "repo" "reset" "-q" "--hard")
    (answer! "")
    (press! "z k")
    (check-equal? '("Drop stash (default stash@{0}): ") (asked))
    (check-equal? (- count 2) (length (stashes)))))

(test "k on the Stashes heading asks, then drops every stash"
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Stashes (")
  (answer! #t)
  (press! "k")
  (check-equal? '("Drop all stashes in refs/stash? ") (asked))
  (check-equal? '() (stashes)))

(test "z b makes a branch at the stash's commit and applies it there"
  (git-test/repositories:write-file! "repo/a.py" "branched\n")
  (git! "repo" "stash" "-q")
  (answer! "" "from-stash")
  (press! "z b")
  (check-equal? '("Branch stash (default stash@{0}): " "Branch name: ") (asked))
  (check-equal? '("from-stash" ()) (list (git-branches-test:head "repo") (stashes))))

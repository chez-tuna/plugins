(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status)
        (git-stash) (git-branches) (hooks) (editing) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(define git! git-test/repositories:git!)

(define write-file! git-test/repositories:write-file!)

(define (out . arguments) (apply git-status-test:git-out "repo" arguments))

(define (asked) (git-branches-test:take-asked!))

(define (press! keys) (git-status-test:press! keys))

(define (stashes) (map git:stash-name (git:stashes repo)))

(define (clean!)
  (git! "repo" "reset" "-q" "--hard")
  (git! "repo" "clean" "-qfd")
  (git! "repo" "stash" "clear"))

(define (conflicting-stash!)
  (clean!)
  (write-file! "repo/c.txt" "a\nb\nc\n")
  (git! "repo" "add" "c.txt")
  (git! "repo" "commit" "-qm" "c")
  (write-file! "repo/c.txt" "a\nSTASH\nc\n")
  (git! "repo" "stash" "-q")
  (write-file! "repo/c.txt" "a\nHEAD\nc\n")
  (git! "repo" "commit" "-qam" "c2")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(stashes . "refs/stash")))
  (git-status-test:go-to! "stash@{0}"))

(test "a on a stash whose apply installs a conflict stops there, asking nothing, saying no Git error, and the stash stays"
  (conflicting-stash!)
  (git-status-test:take-said!)
  (press! "a")
  (check-equal? '() (asked))
  (check-equal? "UU c.txt\n" (out "status" "--porcelain"))
  (check-equal? '() (filter (lambda (m) (git-status-test:contains? m "Git error")) (git-status-test:take-said!)))
  (check-equal? #f (git-mode:last-error repo))
  (check-equal? '("stash@{0}") (stashes)))

(test "A on a stash whose pop conflicts pops with its index, stops at the conflict, and keeps the stash"
  (conflicting-stash!)
  (git-branches-test:answer! #t)
  (press! "A")
  (check-equal? (list (string-append "Pop stash stash@{0} " (git:stash-subject (car (git:stashes repo))) "? ")) (asked))
  (check-equal? "UU c.txt\n" (out "status" "--porcelain"))
  (check-equal? '("stash" "pop" "--index")
                (list-head (git:command-arguments (car (reverse (filter (lambda (c) (equal? "stash" (car (git:command-arguments c)))) (git:commands repo))))) 3))
  (check-equal? 1 (length (stashes))))

(test "A on a stash that applies cleanly pops it"
  (clean!)
  (write-file! "repo/c.txt" "a\nclean\nc\n")
  (git! "repo" "stash" "-q")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "stash@{0}")
  (git-branches-test:answer! #t)
  (press! "A")
  (asked)
  (check-equal? '(" M c.txt\n" ()) (list (out "status" "--porcelain" "--untracked-files=no") (stashes))))

;; A stash git cannot apply over a file with its own changes: the stash's
;; file and the working tree's both changed, and git stash refuses before
;; any merge.
(define (refused-stash! name)
  (let ([file (string-append "repo/" name)])
    (clean!)
    (write-file! file "a\nb\nc\n")
    (git! "repo" "add" name)
    (git! "repo" "commit" "-qm" name)
    (write-file! file "a\nSTASHED\nc\n")
    (git! "repo" "stash" "-q")
    (write-file! file "a\nb\nc\nmine\n"))
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "stash@{0}"))

(test "a over unstaged changes of the stash's files asks how to apply its diff; c cancels and changes nothing"
  (refused-stash! "d.txt")
  (git-branches-test:answer! "c")
  (check-equal? '() (git-status-test:press-reporting! "a"))
  (check-equal? '("Could not apply stash because of unstaged changes.\n\nTo do a tree-way merge, these files have to be staged\n  d.txt\n\n") (asked))
  (check-equal? " M d.txt\n" (out "status" "--porcelain" "--untracked-files=no")))

(test "s stages those files and applies the diff three ways"
  (git-branches-test:answer! "s")
  (press! "a")
  (asked)
  (check-equal? "a\nSTASHED\nc\nmine\n" (call-with-input-file (git-status-test:path "repo/d.txt") get-string-all))
  (check-equal? '("stash@{0}") (stashes)))

(test "r applies it with --reject, leaving what does not fit in a .rej file"
  (refused-stash! "e.txt")
  (write-file! "repo/e.txt" "x\ny\nz\n")
  (git-branches-test:answer! "r")
  (git-status-test:press-reporting! "a")
  (asked)
  (check (file-exists? (git-status-test:path "repo/e.txt.rej"))))

(test "with stash-apply-3way in git-mode:no-confirm it stages and applies three ways without asking"
  (refused-stash! "f.txt")
  (options:set! git-mode:no-confirm (list (git-mode:confirmation stash-apply-3way)))
  (press! "a")
  (options:unset! git-mode:no-confirm)
  (check-equal? '() (asked))
  (check-equal? "M  f.txt\n" (out "status" "--porcelain" "--untracked-files=no")))

(test "z z during a conflict asks first whether to stash and reset; n changes nothing"
  (conflicting-stash!)
  (press! "a")
  (git-branches-test:answer! #f)
  (check-equal? '((git-stash:stash "Abort")) (git-status-test:press-reporting! "z z"))
  (check-equal? '("Stashing and resetting during a merge conflict.  Applying the resulting stash won't restore the merge state.  Proceed anyway? ") (asked))
  (check-equal? "UU c.txt\n" (out "status" "--porcelain")))

(test "k over several stash rows lists them, asks once, and drops them"
  (clean!)
  (write-file! "repo/c.txt" "one\n")
  (git! "repo" "stash" "-q")
  (write-file! "repo/c.txt" "two\n")
  (git! "repo" "stash" "-q")
  (write-file! "repo/c.txt" "three\n")
  (git! "repo" "stash" "-q")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(stashes . "refs/stash")))
  (git-status-test:go-to! "stash@{0}")
  (press! "C-SPC")
  (git-status-test:go-to! "stash@{1}")
  (git-branches-test:answer! #t)
  (press! "k")
  (press! "C-g")
  (check-equal? '("stash@{0}\nstash@{1}\n\nDrop 2 stashes? ") (asked))
  (check-equal? '("stash@{0}") (stashes))
  (check-equal? "one\n" (begin (git! "repo" "stash" "pop" "-q") (call-with-input-file (git-status-test:path "repo/c.txt") get-string-all))))

(test "z B on a stash row asks only the name, makes the branch at the current one, and applies the stash there"
  (clean!)
  (write-file! "repo/c.txt" "here\n")
  (git! "repo" "stash" "-q")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(stashes . "refs/stash")))
  (git-status-test:go-to! "stash@{0}")
  (git-branches-test:answer! "here")
  (press! "z B")
  (check-equal? '("Branch name: ") (asked))
  (check-equal? '("here" "here\n" ("stash@{0}"))
                (list (git-branches-test:head "repo") (call-with-input-file (git-status-test:path "repo/c.txt") get-string-all) (stashes)))
  (git! "repo" "checkout" "-q" "-f" "main"))

(test "z B gives the new branch the upstream an entry of git-branches:upstream-choosers chooses"
  (clean!)
  (write-file! "repo/c.txt" "tracked\n")
  (git! "repo" "stash" "-q")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(stashes . "refs/stash")))
  (git-status-test:go-to! "stash@{0}")
  (let ([entry (lambda (repository branch start) (and (string=? start "main") "main"))])
    (hooks:add! git-branches:upstream-choosers entry)
    (git-branches-test:answer! "tracking")
    (press! "z B")
    (hooks:remove! git-branches:upstream-choosers entry))
  (asked)
  (check-equal? '("tracking" "refs/heads/main") (list (git-branches-test:head "repo") (git-branches-test:config "repo" "branch.tracking.merge")))
  (git! "repo" "checkout" "-q" "-f" "main"))

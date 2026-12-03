(import (tuna) (test) (test-user) (test-runner) (options) (modes) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-diff)
        (with-editor) (git-commit) (git-notes) (transient-test) (git-status-test) (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (out . arguments) (apply git-status-test:git-out "repo" arguments))

(define (note ref revision)
  (guard (c [#t #f]) (out "notes" (string-append "--ref=" ref) "show" revision)))

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

;; The menu reads the settings in a task of its own, which no git command
;; waits for, so a check waits for the menu to show what it expects.
(define (menu-shows expected part)
  (guard (c [(error? c) (void)])
    (test-runner:wait-until (lambda () (equal? expected (part (transient-test:menu))))))
  (check-equal? expected (part (transient-test:menu))))

(define (asked) (git-status-test:take-asked!))

(define %choices '())

(define (choose! . keys) (set! %choices (append %choices keys)))

(define %answered '())

(define %offered '())

(options:set! ask:choice-reader
  (lambda (question choices)
    (set! %answered (cons question %answered))
    (set! %offered (map car choices))
    (let ([key (car %choices)])
      (set! %choices (cdr %choices))
      (cdr (assoc key choices)))))

(define (chosen) (let ([q (reverse %answered)]) (set! %answered '()) q))

(define (refresh!)
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(git! "notes" "--ref=review" "add" "-m" "Looked at" "HEAD~1")
(git! "branch" "other" "HEAD~1")

(test "T shows the notes menu: local and global settings, the arguments for prune, edit and remove, and merge, and the actions"
  (git-status-test:press! "T")
  (menu-shows '("Notes" ("Configure local settings" ("c" "core.notesRef unset") ("d" "notes.displayRef unset"))
                  ("Configure global settings" ("C" "core.notesRef unset") ("D" "notes.displayRef unset"))
                  ("Arguments for prune" ("- n" "Dry run" "--dry-run"))
                  ("Arguments for edit and remove" ("- r" "Manipulate ref" "--ref="))
                  ("Arguments for merge" ("- s" "Merge strategy" "--strategy="))
                  ("Actions" ("T" "Edit") ("r" "Remove") ("m" "Merge") ("p" "Prune")))
                values)
  (git-status-test:press! "C-g"))

(test "T c asks a notes ref among those there are, written without refs/notes/, and sets core.notesRef; c again unsets it, saying nothing; C does so globally"
  (choose! "review")
  (git-status-test:press! "T c")
  (check-equal? '("Set local core.notesRef: ") (chosen))
  (check-equal? "refs/notes/review\n" (out "config" "--local" "core.notesRef"))
  (menu-shows '("c" "core.notesRef refs/notes/review") (lambda (m) (car (cdr (cadr m)))))
  (git-status-test:take-said!)
  (git-status-test:press! "c")
  (check-equal? '() (git-status-test:take-said!))
  (check-equal? '() (git:config-all repo "core.notesRef"))
  (choose! "review")
  (git-status-test:press! "C")
  (check-equal? '("Set global core.notesRef: ") (chosen))
  (check-equal? "refs/notes/review\n" (out "config" "--global" "core.notesRef"))
  (menu-shows '("C" "core.notesRef refs/notes/review") (lambda (m) (car (cdr (caddr m)))))
  (git-status-test:press! "C")
  (check-equal? '() (git:config-all repo "core.notesRef"))
  (git-status-test:press! "C-g"))

(test "T c asks with the core.notesRef in effect, less refs/notes/, as the default"
  (git! "config" "--global" "core.notesRef" "refs/notes/review")
  (choose! "review")
  (git-status-test:press! "T c")
  (check-equal? '(("Set local core.notesRef (default review): ") ("review")) (list (chosen) %offered))
  (check-equal? "refs/notes/review\n" (out "config" "--local" "core.notesRef"))
  (git! "config" "--unset" "core.notesRef")
  (git! "config" "--global" "--unset" "core.notesRef")
  (git-status-test:press! "C-g"))

(test "T d asks the display refs, separated by commas with blanks around them, the ones set filled in, and sets them all; T D sets the global ones"
  (git-status-test:answer! " commits , review")
  (git-status-test:press! "T d")
  (check-equal? '("Set local notes.displayRef: ") (asked))
  (check-equal? '("refs/notes/commits" "refs/notes/review") (git:config-all repo "notes.displayRef"))
  (menu-shows '("d" "notes.displayRef refs/notes/commits, refs/notes/review") (lambda (m) (car (cddr (cadr m)))))
  (git-status-test:answer! "review")
  (git-status-test:press! "D")
  (check-equal? "refs/notes/review\n" (git-status-test:git-out "repo" "config" "--global" "notes.displayRef"))
  (git-status-test:answer! "")
  (git-status-test:press! "d")
  (check-equal? '("refs/notes/review") (git:config-all repo "notes.displayRef"))
  (git-status-test:answer! "")
  (git-status-test:press! "D")
  (check-equal? '() (git:config-all repo "notes.displayRef"))
  (asked)
  (git-status-test:press! "C-g"))

(test "T T asks the commit, the branch or commit at point by default, and opens NOTES_EDITMSG as a message buffer; C-c C-c keeps the note"
  (git-status-test:go-to! "Untracked files")
  (git-status-test:answer! "")
  (git-status-test:press-done! "T T")
  (check-equal? '("Edit notes (default main): ") (asked))
  (let ([b (git-status-test:wait-until-shown "NOTES_EDITMSG")])
    (check (buffers:with-buffer b (git-commit:mode)))
    (check-equal? '() (filter (lambda (v) (and (views:buffer v) (modes:derived? (modes:major-mode (views:buffer v)) git-diff:mode))) (layout:views)))
    (buffers:replace! b 1 1 "Main's note\n")
    (git-status-test:press! "C-c C-c"))
  (test-runner:wait-until (lambda () (git:command-exit (car (reverse (git:commands repo))))))
  (git-status-test:settle!)
  (check-equal? '("notes" "edit" "main") (last-command))
  (check-equal? "Main's note\n" (note "commits" "main")))

(test "T -r T edits the note in the ref given, read among the notes refs; C-c C-k leaves it as it was"
  (choose! "review")
  (git-status-test:answer! "other")
  (git-status-test:press! "T - r")
  (git-status-test:press-done! "T")
  (check-equal? '("Manipulate ref: ") (chosen))
  (check-equal? '("Edit notes (default main): ") (asked))
  (git-status-test:wait-until-shown "NOTES_EDITMSG")
  (git-status-test:press! "C-c C-k")
  (check-equal? '("notes" "--ref=refs/notes/review" "edit" "other") (last-command))
  (check-equal? "Looked at\n" (note "review" "other")))

(test "T T on a stash's row asks with the stash as the default"
  (git-test/repositories:write-file! "repo/stashed.txt" "x\n")
  (git! "stash" "push" "-q" "-u" "-m" "Kept" "--" "stashed.txt")
  (refresh!)
  (git-status-test:go-to-section! '(stash . "stash@{0}") '(stashes . "refs/stash"))
  (git-status-test:answer! "")
  (git-status-test:press-done! "T T")
  (check-equal? '("Edit notes (default stash@{0}): ") (asked))
  (git-status-test:wait-until-shown "NOTES_EDITMSG")
  (git-status-test:press! "C-c C-k")
  (check-equal? '("notes" "edit" "stash@{0}") (last-command))
  (git! "stash" "drop" "-q")
  (refresh!))

(test "T r asks the commit and removes its note, asking nothing more"
  (git-status-test:answer! "main")
  (git-status-test:press! "T r")
  (check-equal? '("Remove notes (default main): ") (asked))
  (check-equal? '("notes" "remove" "main") (last-command))
  (check-equal? #f (note "commits" "main")))

(test "T m asks the reference and merges it into the current notes ref, passing the menu's strategy"
  (git! "notes" "add" "-m" "Mine" "other")
  (choose! "ours")
  (git-status-test:answer! "review")
  (git-status-test:press! "T - s m")
  (check-equal? '("Merge strategy: ") (chosen))
  (check-equal? '("Merge reference: ") (asked))
  (check-equal? '("notes" "merge" "--strategy=ours" "review") (last-command))
  (check-equal? "Mine\n" (note "commits" "other")))

(test "T m refuses an empty reference and one holding blanks, running nothing; blanks around it are dropped"
  (let ([commands (length (git:commands repo))])
    (git-status-test:answer! "  ")
    (check-equal? '((git-notes:merge "Need non-empty input")) (git-status-test:press-reporting! "T m"))
    (git-status-test:answer! "re view")
    (check-equal? '((git-notes:merge "Input contains whitespace")) (git-status-test:press-reporting! "T m"))
    (check-equal? commands (length (git:commands repo))))
  (git-status-test:answer! " review ")
  (git-status-test:press! "T m")
  (check-equal? '("notes" "merge" "review") (last-command))
  (asked))

(test "during a notes merge T shows Commit merge and Abort merge in place of the other actions, and c commits the merge"
  (git! "notes" "--ref=third" "add" "-m" "Third" "other")
  (git-test/repositories:run! "repo" "sh" "-c" "git notes merge -s manual third >/dev/null 2>&1 || true")
  (refresh!)
  (git-status-test:press! "T")
  (menu-shows '("Notes" ("Configure local settings" ("d" "notes.displayRef unset"))
                  ("Configure global settings" ("C" "core.notesRef unset") ("D" "notes.displayRef unset"))
                  ("Actions" ("c" "Commit merge") ("a" "Abort merge")))
                values)
  (git-status-test:press! "a")
  (check-equal? '("notes" "merge" "--abort") (last-command))
  (git-test/repositories:run! "repo" "sh" "-c" "git notes merge -s manual third >/dev/null 2>&1 || true")
  (git-test/repositories:write-file! (string-append "repo/.git/NOTES_MERGE_WORKTREE/" (substring (out "rev-parse" "other") 0 40)) "Merged\n")
  (refresh!)
  (git-status-test:press! "T c")
  (check-equal? '("notes" "merge" "--commit") (last-command))
  (check-equal? "Merged\n" (note "commits" "other")))

(test "T p prunes notes; with --dry-run it shows the command log first"
  (git-status-test:press! "T p")
  (check-equal? '("notes" "prune") (last-command))
  (git-status-test:press! "T - n p")
  (check-equal? '("notes" "prune" "--dry-run") (last-command))
  (check-equal? "*git-commands: repo*" (git-status-test:shown-buffer))
  (git-status-test:press! "q"))

(test "a commit buffer shows the commit's notes between its message and its diffstat, each ref's note headed by its first line and the ref, the default ref's shown and the others hidden"
  (git! "notes" "add" "-f" "-m" "Note line\n\nMore of it" "HEAD~1")
  (git! "config" "notes.displayRef" "refs/notes/review")
  (layout:select! (layout:display-buffer (git-diff:show-revision repo "HEAD~1" '())))
  (git-status-test:settle!)
  (let* ([shown (git-status-test:status)]
         [at (lambda (text) (let loop ([ls shown] [i 0]) (cond [(null? ls) #f] [(equal? (car ls) text) i] [else (loop (cdr ls) (+ i 1))])))])
    (check (< (at "Second commit") (at "Note line (commits)") (at "More of it") (at "Looked at (review)…") (at "1 file changed, 1 insertion(+)")))
    (check-equal? '(#f #t) (map (lambda (ref) (ui:section-hidden? (git-status-test:view) (git-status-test:section (cons 'notes ref))))
                               '("refs/notes/commits" "refs/notes/review"))))
  (git! "config" "--unset" "notes.displayRef"))

(test "T is bound in Git buffers and the dispatch menu offers T Note"
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:press! "?")
  (check (member '("T" "Note") (cadr (transient-test:menu))))
  (git-status-test:press! "C-g"))

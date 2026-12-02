(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (buffers) (views) (layout) (ui) (files) (git) (git-mode)
        (git-status) (git-worktrees) (transient-test) (git-status-test) (git-worktrees-test))

(define repo (git-worktrees-test:repository!))

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(define (last-command r) (git:command-arguments (car (reverse (git:commands r)))))

(define (commands-since r n) (map git:command-arguments (list-tail (git:commands r) n)))

(define (home name) (git-worktrees-test:path name))

(define (back-to-repo!)
  (git-status:show repo)
  (git-status-test:settle!))

(test "Z shows the worktree menu, and so does %"
  (git-status-test:press! "Z")
  (check-equal? '("Worktree" ("Create new" ("b" "worktree") ("c" "branch and worktree"))
                  ("Commands" ("m" "Move worktree") ("k" "Delete worktree") ("g" "Visit worktree")))
                (transient-test:menu))
  (git-status-test:press! "C-g")
  (git-status-test:press! "%")
  (check-equal? "Worktree" (car (transient-test:menu)))
  (git-status-test:press! "C-g"))

(test "Z b asks what to check out, leaving out branches a worktree has, then the folder beside the repository, PREFIX_ for a commit, and shows the new worktree's status"
  (answer! "HEAD~2" (home "repo_"))
  (git-status-test:take-folders!)
  (git-status-test:press! "Z b")
  (check-equal? '("In new worktree; checkout: " "Checkout HEAD~2 in new worktree: ") (asked))
  (check-equal? (list (list (home "") "repo_")) (git-status-test:take-folders!))
  (check-equal? (list "worktree" "add" (home "repo_") "HEAD~2") (last-command repo))
  (check-equal? "*git: repo_*" (git-status-test:shown-buffer))
  (check (member (string-append (home "repo_") "/") (git-worktrees-test:worktree-paths repo)))
  (back-to-repo!))

(test "Z b on a local branch fills in PREFIX_BRANCH with its slashes as dashes"
  (git-worktrees-test:git! "branch" "fix/one" "HEAD~1")
  (answer! "fix/one" (home "repo_fix-one"))
  (git-status-test:take-folders!)
  (git-status-test:press! "Z b")
  (check-equal? '("In new worktree; checkout: " "Checkout fix/one in new worktree: ") (asked))
  (check-equal? (list (list (home "") "repo_fix-one")) (git-status-test:take-folders!))
  (check-equal? "*git: repo_fix-one*" (git-status-test:shown-buffer))
  (back-to-repo!))

(test "Z c asks the start and the new branch's name as b c does, then the folder, and runs git worktree add -b"
  (answer! "" "feature" (home "repo_feature"))
  (git-status-test:take-folders!)
  (git-status-test:press! "Z c")
  (check-equal? '("In new worktree; checkout new branch starting at (default main): " "Name for new branch: "
                  "Checkout feature in new worktree: ")
                (asked))
  (check-equal? (list (list (home "") "repo_feature")) (git-status-test:take-folders!))
  (check-equal? (list "worktree" "add" "-b" "feature" (home "repo_feature") "main") (last-command repo))
  (check-equal? "*git: repo_feature*" (git-status-test:shown-buffer))
  (back-to-repo!))

(test "with git-worktrees:read-folder set, Z b and Z c ask the folder through it, with the question and the branch or #f"
  (let ([calls '()])
    (options:set! git-worktrees:read-folder (lambda (question branch) (set! calls (cons (list question branch) calls)) (home "elsewhere")))
    (answer! "HEAD~3")
    (git-status-test:press! "Z b")
    (asked)
    (check-equal? '(("Checkout HEAD~3 in new worktree: " #f)) calls)
    (check-equal? (list "worktree" "add" (home "elsewhere") "HEAD~3") (last-command repo))
    (options:unset! git-worktrees:read-folder)
    (back-to-repo!)))

(define (slashed p) (string-append p "/"))

(test "Z m asks which worktree among those but the main one and where to, then runs git worktree move"
  (answer! (slashed (home "repo_")) (home "moved"))
  (git-status-test:press! "Z m")
  (check-equal? '("Move worktree: " "Move worktree to: ") (asked))
  (check-equal? (list "worktree" "move" (home "repo_") (home "moved")) (last-command repo))
  (check (member (slashed (home "moved")) (git-worktrees-test:worktree-paths repo)))
  (check (not (member (slashed (home "repo_")) (git-worktrees-test:worktree-paths repo)))))

(test "Z m into a folder that exists puts the worktree inside it"
  (git-test/repositories:run! "" "mkdir" "existing")
  (answer! (slashed (home "elsewhere")) (home "existing"))
  (git-status-test:press! "Z m")
  (asked)
  (check (member (slashed (home "existing/elsewhere")) (git-worktrees-test:worktree-paths repo))))

(test "Z m from the moved worktree's own status buffer shows its status at the new place"
  (git-status:show (git:find-repository (home "moved")))
  (git-status-test:settle!)
  (answer! (slashed (home "moved")) (home "moved-again"))
  (git-status-test:press! "Z m")
  (asked)
  (check-equal? "*git: moved-again*" (git-status-test:shown-buffer))
  (check (not (find (lambda (b) (equal? (buffers:name b) "*git: moved*")) (buffers:all))))
  (back-to-repo!))

(hooks:add! git-status:sections git-worktrees:section 80)

(test "with git-worktrees:section added, the status buffer lists the worktrees, branch or commit padded, then the path, relative when shorter"
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (let ([lines (git-status-test:status)] [paths (git-worktrees-test:worktree-paths repo)])
    (check (member (format "Worktrees (~a)" (length paths)) lines))
    (check (member (string-append "main    " (files:abbreviated-path (slashed (home "repo")))) lines))
    (check (member "fix/one ~/repo_fix-one/" lines))
    (check (member "feature ~/repo_feature/" lines))
    (check (member (string-append (git-worktrees-test:trimmed (git-worktrees-test:out "rev-parse" "--short=7" "HEAD~2")) " ~/moved-again/") lines))))

(test "a worktree's path shows relative to the repository's root when that is shorter"
  (git-worktrees-test:git! "worktree" "add" "-q" (home "repo/inner") "HEAD~1")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (check (member (string-append (git-worktrees-test:trimmed (git-worktrees-test:out "rev-parse" "--short=7" "HEAD~1")) " inner/")
                 (git-status-test:status)))
  (git-worktrees-test:git! "worktree" "remove" (home "repo/inner"))
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(test "Z m on the main worktree's row says it may not move"
  (git-status-test:go-to! "main    ")
  (answer! "" (home "nowhere"))
  (check-equal? '((git-worktrees:move "You may not move the main working tree")) (git-status-test:press-reporting! "Z m"))
  (check-equal? (list (string-append "Move worktree (default " (slashed (home "repo")) "): ") "Move worktree to: ") (asked)))

(test "k on a clean worktree's row asks Delete worktree \"NAME\"?, removes it with --force, then prunes; its branch stays"
  (git-status-test:go-to! "feature ~/repo_feature/")
  (let ([n (length (git:commands repo))])
    (answer! "" #t)
    (git-status-test:press! "k")
    (check-equal? (list (string-append "Delete worktree (default " (slashed (home "repo_feature")) "): ") "Delete worktree \"repo_feature\"? ")
                  (asked))
    (check-equal? (list (list "worktree" "remove" "--force" (home "repo_feature")) '("worktree" "prune")) (commands-since repo n)))
  (check (not (file-exists? (home "repo_feature"))))
  (check (not (member (slashed (home "repo_feature")) (git-worktrees-test:worktree-paths repo))))
  (check-equal? "feature" (git-worktrees-test:trimmed (git-worktrees-test:out "branch" "--list" "feature" "--format=%(refname:short)"))))

(test "Z k: answering n deletes nothing; with delete in git-mode:no-confirm, a clean worktree goes unasked"
  (git-status-test:go-to! "Head:")
  (answer! (slashed (home "repo_fix-one")) #f)
  (check-equal? '((git-mode:confirm "Abort")) (git-status-test:press-reporting! "Z k"))
  (asked)
  (check (file-exists? (home "repo_fix-one")))
  (options:set! git-mode:no-confirm (list (git-mode:confirmation delete)))
  (answer! (slashed (home "repo_fix-one")))
  (git-status-test:press! "Z k")
  (check-equal? '("Delete worktree: ") (asked))
  (check (not (file-exists? (home "repo_fix-one"))))
  (options:unset! git-mode:no-confirm))

(test "Z k on a worktree with uncommitted changes asks Delete worktree \"NAME\" despite uncommitted changes?, whatever git-mode:no-confirm holds"
  (git-worktrees-test:git! "worktree" "add" "-q" (home "repo_dirty") "HEAD~1")
  (git-test/repositories:write-file! "repo_dirty/new.txt" "new\n")
  (options:set! git-mode:no-confirm (list (git-mode:confirmation delete) (git-mode:confirmation trash)))
  (answer! (slashed (home "repo_dirty")) #f)
  (check-equal? '((git-worktrees:delete "Abort")) (git-status-test:press-reporting! "Z k"))
  (check-equal? '("Delete worktree: " "Delete worktree \"repo_dirty\" despite uncommitted changes? ") (asked))
  (check (file-exists? (home "repo_dirty/new.txt")))
  (answer! (slashed (home "repo_dirty")) #t)
  (git-status-test:press! "Z k")
  (asked)
  (check (not (file-exists? (home "repo_dirty"))))
  (options:unset! git-mode:no-confirm))

(test "while files:delete-by-moving-to-trash? holds, Z k asks Trash worktree \"NAME\"? and moves the folder to the trash, then prunes"
  (git-worktrees-test:git! "worktree" "add" "-q" (home "repo_trash") "HEAD~1")
  (options:set! files:delete-by-moving-to-trash? #t)
  (let ([n (length (git:commands repo))])
    (answer! (slashed (home "repo_trash")) #t)
    (git-status-test:press! "Z k")
    (check-equal? '("Delete worktree: " "Trash worktree \"repo_trash\"? ") (asked))
    (check-equal? '(("worktree" "prune")) (commands-since repo n)))
  (check (not (file-exists? (home "repo_trash"))))
  (check (file-exists? (home ".local/share/Trash/files/repo_trash")))
  (check (not (member (slashed (home "repo_trash")) (git-worktrees-test:worktree-paths repo))))
  (options:unset! files:delete-by-moving-to-trash?))

(test "Z k on the main worktree's row says it would delete the shared .git folder"
  (git-status-test:go-to! "main    ")
  (answer! "")
  (check-equal? (list (list 'git-worktrees:delete (string-append "Deleting " (slashed (home "repo")) " would delete the shared .git directory")))
                (git-status-test:press-reporting! "Z k"))
  (asked))

(test "a remove git refuses, as of a locked worktree, stops before the prune"
  (git-worktrees-test:git! "worktree" "add" "-q" (home "repo_locked") "HEAD~1")
  (git-worktrees-test:git! "worktree" "lock" (home "repo_locked"))
  (git-status-test:take-said!)
  (let ([n (length (git:commands repo))])
    (answer! (slashed (home "repo_locked")) #t)
    (git-status-test:press! "Z k")
    (asked)
    (check-equal? (list (list "worktree" "remove" "--force" (home "repo_locked"))) (commands-since repo n)))
  (check (exists (lambda (s) (git-status-test:contains? s "Git error: cannot remove a locked working tree")) (git-status-test:take-said!)))
  (check (file-exists? (home "repo_locked"))))

(test "Z k from the deleted worktree's own status buffer shows the main worktree's status, reporting nothing"
  (git-worktrees-test:git! "worktree" "add" "-q" (home "repo_self") "HEAD~1")
  (git-status:show (git:find-repository (home "repo_self")))
  (git-status-test:settle!)
  (answer! (slashed (home "repo_self")) #t)
  (check-equal? '() (git-status-test:press-reporting! "Z k"))
  (check-equal? (list "Delete worktree: " "Delete worktree \"repo_self\"? ")
                (asked))
  (check-equal? "*git: repo*" (git-status-test:shown-buffer))
  (check (not (file-exists? (home "repo_self"))))
  (check (not (find (lambda (b) (equal? (buffers:name b) "*git: repo_self*")) (buffers:all)))))

(test "Z g asks among the other worktrees and shows the status of the one chosen"
  (git-status-test:go-to! "Head:")
  (answer! (slashed (home "repo_locked")))
  (git-status-test:press! "Z g")
  (check-equal? '("Show status for worktree: ") (asked))
  (check-equal? "*git: repo_locked*" (git-status-test:shown-buffer))
  (back-to-repo!))

(test "RET on a worktree row shows its status; on the current worktree's row, its folder in the parent's listing"
  (git-status-test:go-to! "~/moved-again/")
  (git-status-test:press! "RET")
  (check-equal? "*git: moved-again*" (git-status-test:shown-buffer))
  (back-to-repo!)
  (git-status-test:go-to! "main    ")
  (git-status-test:press! "RET")
  (check-equal? "~/" (git-status-test:shown-buffer))
  (check (git-status-test:contains? (git-status-test:point-line) "repo"))
  (back-to-repo!))

(test "the dispatch menu lists Z Worktree"
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:press! "?")
  (let ([groups (cdr (transient-test:menu))])
    (check (member '("Z" "Worktree") (apply append (map (lambda (g) (if (string? (car g)) (cdr g) g)) groups)))))
  (git-status-test:press! "C-g"))

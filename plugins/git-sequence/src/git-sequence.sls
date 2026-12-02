#!tuna
(import (git) (git-mode) (git-log) (git-diff) (git-status) (git-commit) (git-branches) (git-file) (with-editor) (transient)
        (auto-mode) (files) (undo) (editing) (buffers) (document) (views) (layout) (keys) (commands) (modes) (ask) (faces) (hooks) (options) (tables)
        (ui) (web) (haml))

(define %self (current-owner))

(define (%strings? v) (and (list? v) (for-all string? v)))

(options:define-option merge-arguments '() %strings? "The arguments the merge menu starts with.")

(options:define-option rebase-arguments '("--autostash") %strings? "The arguments the rebase menu starts with.")

(options:define-option cherry-pick-arguments '("--ff") %strings? "The arguments the cherry-pick menu starts with.")

(options:define-option revert-arguments '("--edit") %strings? "The arguments the revert menu starts with.")

(options:define-option todo-advance? #t boolean? "Whether setting a todo line's action moves to the next line.")

(options:define-option confirm-cancel? #t boolean? "Whether C-c C-k on an edited todo asks before git aborts the rebase.")

(options:define-option todo-instructions? #t boolean? "Whether the todo buffer shows its keys as comments in place of git's.")

;;; Shared

(define (%starts? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))

(define (%line repository arguments)
  (guard (c [(git:failed-condition? c) #f])
    (let ([ls (git:output-lines (git:query repository arguments))]) (and (pair? ls) (car ls)))))

(define (%rev-parse repository revision) (%line repository (list "rev-parse" "--verify" "-q" revision)))

(define (%current-branch repository) (git:head-branch repository))

(define (%state repository) (git:sequence-state repository))

(define (%kind? repository . kinds)
  (let ([s (%state repository)]) (and s (memq (git:sequence-kind s) kinds) #t)))

(define (%merging? repository) (%kind? repository (git:operation merge)))

(define (%rebasing? repository) (%kind? repository (git:operation rebase) (git:operation rebase-apply)))

(define (%sequencing? repository) (%kind? repository (git:operation cherry-pick) (git:operation revert)))

;; As Magit's magit-anything-modified-p: a tracked file changed, staged or
;; not; untracked files do not count.
(define (%modified? repository) (pair? (git:status-entries (git:status repository))))

(define (%unstaged? repository) (pair? (git:diff repository '())))

(define (%staged? repository) (pair? (git:diff repository '("--cached"))))

(define (%ancestor? repository a b) (guard (c [(git:failed-condition? c) #f]) (git:merged? repository a b)))

(define (%editor) (with-editor:environment "GIT_EDITOR"))

;; As Magit's magit-run-git-sequencer.
(define (%sequencer! repository arguments . environment)
  (git-mode:start repository arguments (lambda (command) (void)) (append (%editor) (apply append environment)))
  (void))

(define (%start! repository arguments)
  (git-mode:start repository arguments (lambda (command) (void)))
  (void))

;; A command of several git steps stops at the first git refuses, as
;; Magit's do, the refusal having said Git error already.
(define (%steps repository thunk) (git-mode:call-with-failures-reported repository thunk))

(define (%region-commits) (git-mode:region-values 'commit))

(define (%option-reader prompt choices)
  (lambda (question)
    (ask:choice (string-append prompt ": ") (map (lambda (c) (cons c c)) choices))))

(define (%gpg-sign) (transient:at-level 5 (transient:valued-switch "- S" "Sign using gpg" "--gpg-sign=" (lambda (q) (ask:line "Sign using gpg: ")))))

(define (%signoff) (transient:at-level 6 (transient:switch "+ s" "Add Signed-off-by trailer" "--signoff")))

;; A menu's scope is the repository it was shown for, read when it is
;; drawn, so what a stopped operation offers follows git's state.
(define-record-type %menu-scope
  (sealed #t)
  (fields repository (mutable upstream) (mutable push-branch)))

(define (%scope-repository) (let ([s (transient:scope)]) (and (%menu-scope? s) (%menu-scope-repository s))))

;; A menu draws with no git process, so a key typed after the menu's own
;; finds its entries; the branch's upstream and push branch, which take
;; one, are read after it shows, and drawn as they arrive.
(define (%show-menu! menu)
  (let* ([repository (git-mode:current-repository)] [scope (make-%menu-scope repository #f #f)])
    (transient:show! menu scope)
    (%in-task
      (lambda ()
        (let* ([branch (%current-branch repository)] [remote (and branch (git:push-remote repository branch))])
          (%menu-scope-upstream-set! scope (or (and branch (git:upstream repository branch)) 'none))
          (%menu-scope-push-branch-set! scope (if remote (string-append remote "/" branch) 'none)))))))

;;; Merge, as Magit's magit-merge.el

(transient:define-menu merge-menu "Merging branches."
  (title "Merge")
  (arguments merge-arguments)
  (incompatible ("--ff-only" "--no-ff")))

;; As Magit's magit-merge-assert.
(define (%merge-assert! repository)
  (when (%modified? repository)
    (git-mode:confirm (git-mode:confirmation merge-dirty) "Merging with dirty worktree is risky.  Continue? ")))

(define (%check-revisions who revisions)
  (unless (%strings? revisions) (assertion-violation who "not a list of strings" revisions)))

(commands:define-command (merge [revisions (git-mode:read-other-branches-or-commits "Merge")] [arguments (transient:arguments merge-menu)]
                                [no-commit (commands:prefix-argument)])
  "Merges REVISIONS into the current branch with git's own message, or with C-u stops before committing; several revisions make an octopus merge."
  (%check-revisions 'git-sequence:merge revisions)
  (let ([repository (git-mode:current-repository)])
    (%merge-assert! repository)
    (%start! repository (append (list "merge" (if no-commit "--no-commit" "--no-edit")) arguments revisions))))

(define (%with-no-ff arguments) (if (member "--no-ff" arguments) (remove "--ff-only" arguments) (cons "--no-ff" (remove "--ff-only" arguments))))

(commands:define-command (merge-edit-message [revisions (git-mode:read-other-branches-or-commits "Merge")] [arguments (transient:arguments merge-menu)])
  "Merges REVISIONS, git merge --edit --no-ff, opening the message buffer."
  (%check-revisions 'git-sequence:merge-edit-message revisions)
  (let ([repository (git-mode:current-repository)])
    (%merge-assert! repository)
    (%sequencer! repository (append (list "merge" "--edit") (%with-no-ff arguments) revisions))))

(commands:define-command (merge-no-commit [revisions (git-mode:read-other-branches-or-commits "Merge")] [arguments (transient:arguments merge-menu)])
  "Merges REVISIONS but stops before committing, git merge --no-commit --no-ff."
  (%check-revisions 'git-sequence:merge-no-commit revisions)
  (let ([repository (git-mode:current-repository)])
    (%merge-assert! repository)
    (%start! repository (append (list "merge" "--no-commit") (if (member "--no-ff" arguments) arguments (cons "--no-ff" arguments)) revisions))))

(commands:define-command (merge-squash [revision (git-mode:read-other-branch-or-commit "Squash")])
  "Squashes REVISION into the current branch without committing, git merge --squash."
  (let ([repository (git-mode:current-repository)])
    (%merge-assert! repository)
    (%start! repository (list "merge" "--squash" revision))))

(commands:define-command (merge-preview [revision (git-mode:read-other-branch-or-commit "Preview merge")])
  "Shows what merging REVISION into the current branch would change, conflicts as marker lines."
  (let* ([repository (git-mode:current-repository)]
         [b (git-diff:show repository (git-diff:preview-spec revision (%current-branch repository)) (git:diff-arguments))])
    (layout:select! (layout:display-buffer b))))

;; As Magit's magit--merge-absorb: the branch's commits reach its push
;; branch first, so a pull request is not left on old ones; once merged,
;; the branch goes.
(define (%absorb! repository branch arguments)
  (when (equal? branch (git:main-branch repository))
    (unless (ask:yes-or-no? (string-append "Do you really want to merge \"" branch "\" into another branch? "))
      (error 'git-sequence:absorb "Abort")))
  (let ([remote (git:push-remote repository branch)])
        (when (and remote (member (string-append remote "/" branch) (git:remote-branches repository)))
          (git-mode:run repository (list "push" "-v" "--force-with-lease" remote (string-append branch ":refs/heads/" branch)))))
      (let ([pr (git:config repository (string-append "branch." branch ".pullRequest"))])
        (git-mode:run repository
          (append '("merge") arguments
                  (if pr
                      (list "-m" (string-append "Merge branch '" branch "'"
                                                (let ([current (%current-branch repository)])
                                                  (if (equal? current (git:main-branch repository)) "" (string-append " into " current)))
                                                " [#" pr "]"))
                      '("--no-edit"))
                  (list branch))))
  (git:set-config! repository (string-append "branch." branch ".pushRemote") #f)
  (git-mode:run repository (list "branch" "-D" branch)))

(commands:define-command (absorb [branch (git-mode:read-other-local-branch "Absorb branch")] [arguments (transient:arguments merge-menu)])
  "Merges the local BRANCH into the current one and deletes it, pushing it to its push branch first."
  (let ([repository (git-mode:current-repository)])
    (%steps repository (lambda () (%absorb! repository branch arguments)))))

(define (%read-dissolve-target)
  (let* ([repository (git-mode:current-repository)] [current (%current-branch repository)]
         [upstream (and current (git:upstream repository current))]
         [locals (map git:branch-name (git:branches repository "refs/heads"))])
    (git-mode:read-other-local-branch (string-append "Merge \"" (or current (%rev-parse repository "HEAD")) "\" into")
                                      #f (and upstream (member upstream locals) upstream))))

(commands:define-command (dissolve [branch (%read-dissolve-target)] [arguments (transient:arguments merge-menu)])
  "Checks out BRANCH and absorbs the branch that was current into it; a detached HEAD is merged with the message buffer."
  (let* ([repository (git-mode:current-repository)] [current (%current-branch repository)] [head (%rev-parse repository "HEAD")])
    (%steps repository
      (lambda ()
        (git-mode:run repository (list "checkout" branch))
        (if current
            (%absorb! repository current arguments)
            (%sequencer! repository (append '("merge") arguments (list head))))))))

(commands:define-command (merge-abort)
  "Aborts the merge in progress, git merge --abort, asking first."
  (let ([repository (git-mode:current-repository)])
    (unless (%merging? repository) (error 'git-sequence:merge-abort "No merge in progress"))
    (git-mode:confirm (git-mode:confirmation abort-merge) "Abort merge? ")
    (%start! repository '("merge" "--abort"))))

(commands:define-command (show-merge-menu)
  "Shows the merge menu."
  (%show-menu! merge-menu))

;;; Rebase, as Magit's magit-sequence.el

(transient:define-menu rebase-menu "Rebasing the current branch and rewriting its commits."
  (title "Rebase")
  (arguments rebase-arguments))

(define (%sequence-editor) (with-editor:environment "GIT_SEQUENCE_EDITOR"))

(define (%rebase! repository arguments target)
  (%sequencer! repository (append '("rebase") arguments (list target))))

(define (%read-branch-of repository question)
  (let ([names (append (map git:branch-name (git:branches repository "refs/heads")) (git:remote-branches repository))])
    (ask:choice question (map (lambda (n) (cons n n)) names))))

(commands:define-command (rebase-onto-upstream [arguments (transient:arguments rebase-menu)] [set (commands:prefix-argument)])
  "Rebases the current branch onto its upstream; with C-u or no upstream, asks for one and sets it first."
  (let* ([repository (git-mode:current-repository)]
         [branch (or (%current-branch repository) (error 'git-sequence:rebase-onto-upstream "No branch is checked out"))]
         [upstream (and (not set) (git:upstream repository branch))]
         [chosen (and (not upstream) (%read-branch-of repository (string-append "Set upstream of " branch " and rebase onto that: ")))])
    (%steps repository
      (lambda ()
        (when chosen (git-mode:run repository (list "branch" (string-append "--set-upstream-to=" chosen) branch)))
        (%rebase! repository arguments (or upstream chosen))))))

(commands:define-command (rebase-onto-push-branch [arguments (transient:arguments rebase-menu)] [set (commands:prefix-argument)])
  "Rebases the current branch onto its push branch; with C-u or no push remote, asks for one and sets it first."
  (let* ([repository (git-mode:current-repository)]
         [branch (or (%current-branch repository) (error 'git-sequence:rebase-onto-push-branch "No branch is checked out"))]
         [remote (and (not set) (git:push-remote repository branch))]
         [chosen (and (not remote) (ask:choice (string-append "Set push-remote of " branch " and rebase onto that: ")
                                               (map (lambda (r) (cons r r)) (git:remotes repository))))])
    (%steps repository
      (lambda ()
        (when chosen (git:set-config! repository (string-append "branch." branch ".pushRemote") chosen))
        (%rebase! repository arguments (string-append (or remote chosen) "/" branch))))))

(commands:define-command (rebase-elsewhere [target (git-mode:read-other-branch-or-commit "Rebase onto")] [arguments (transient:arguments rebase-menu)])
  "Rebases the current branch onto TARGET."
  (let ([repository (git-mode:current-repository)])
    (ask:message "Rebasing...")
    (%rebase! repository arguments target)
    (ask:message "Rebasing...done")))

(define (%upstream-of-current repository)
  (let ([b (%current-branch repository)]) (and b (git:upstream repository b))))

(commands:define-command (rebase-subset [newbase (git-mode:read-other-branch-or-commit "Rebase subset onto" #f (%upstream-of-current (git-mode:current-repository)))]
                                        [arguments (transient:arguments rebase-menu)])
  "Rebases the commits from one picked in a log to HEAD onto NEWBASE."
  (let ([repository (git-mode:current-repository)])
    (git-log:select repository
      (string-append "Type C-c C-c on a commit to rebase it and commits above it onto " newbase ", or C-c C-k to abort")
      (lambda (commit)
        (ask:message "Rebasing...")
        (%sequencer! repository (append (list "rebase" "--onto" newbase (string-append commit "^")) arguments))
        (ask:message "Rebasing...done"))
      #f)))

;; As Magit's magit-rebase-interactive-1. A todo edited by a procedure
;; is written with # as its comment character, as Magit's Perl editor
;; expects, so the procedure reads one.
(define (%interactive! repository commit arguments usage editor delay? noassert? confirm? exact?)
  (when (and commit (not (%ancestor? repository commit "HEAD")))
    (error 'git-sequence:rebase-interactive (string-append commit " isn't an ancestor of HEAD")))
  (let* ([root? (and commit (not (%rev-parse repository (string-append commit "^"))))]
         [arguments (if root? (cons "--root" arguments) arguments)]
         [since (and commit (if (or root? exact?) commit (string-append commit "^")))]
         [since (if (and since (not noassert?))
                    (git-commit:check-rewrite repository since delay? (exists (lambda (a) (%starts? a "--rebase-merges")) arguments))
                    since)])
    (if (and since (not confirm?))
        (%sequencer! repository (append (if (procedure? editor) '("-c" "core.commentChar=#") '()) '("rebase" "-i") arguments (if root? '() (list since)))
                     (cond
                       [(not editor) (%sequence-editor)]
                       [(string? editor) (list (cons "GIT_SEQUENCE_EDITOR" editor))]
                       [else (with-editor:procedure-environment "GIT_SEQUENCE_EDITOR" (editor since))]))
        (git-log:select repository usage
          (lambda (picked) (%interactive! repository picked arguments usage editor delay? noassert? #f exact?))
          #f))))

(define (%commit-at-point) (git-mode:value-at-point '(commit)))

(define (%target since)
  (let ([n (string-length since)])
    (if (and (fx> n 0) (char=? (string-ref since (fx- n 1)) #\^)) (substring since 0 (fx- n 1)) since)))

;; Tuna edits the todo itself where Magit runs Perl: the first pick of
;; the commit becomes ACTION, or for removal noop and a commented pick,
;; as magit-rebase--perl-editor writes.
(define (%todo-editor repository action)
  (lambda (since)
    (let ([full (%rev-parse repository (string-append (%target since) "^{commit}"))] [char #\#])
      (lambda (path)
        (let* ([lines (git:parse-todo (call-with-port (open-file-input-port path) get-bytevector-all) char)]
               [first? (lambda (l) (and (equal? (git:todo-line-action l) "pick") (not (git:todo-line-comment? l))
                                        (git:todo-line-target l) (%starts? full (git:todo-line-target l))))]
               [done #f]
               [edited (apply append
                         (map (lambda (l)
                                (if (and (not done) (first? l))
                                    (begin
                                      (set! done #t)
                                      (if (eq? action 'remove)
                                          (list (git:todo-line "noop" #f #f #f)
                                                (git:commented-todo-line "pick" #f (git:todo-line-target l) (git:todo-line-trailer l)))
                                          (list (git:todo-line (symbol->string action) #f (git:todo-line-target l) (git:todo-line-trailer l)))))
                                    (list l)))
                              lines))])
          (unless done (error 'git-sequence (string-append "No pick of " full " in the todo list")))
          (call-with-port (open-file-output-port path (file-options no-fail)) (lambda (p) (put-bytevector p (git:write-todo edited char)))))))))

(commands:define-command (rebase-interactive [commit (%commit-at-point)] [arguments (transient:arguments rebase-menu)])
  "Rebases the commits from COMMIT, the commit at point or one picked in a log, to HEAD, showing git's todo list first."
  (%interactive! (git-mode:current-repository) commit arguments
                 "Type C-c C-c on a commit to rebase it and all commits above it, or C-c C-k to abort" #f #t #f #f #f))

(commands:define-command (rebase-edit-commit [commit (%commit-at-point)] [arguments (transient:arguments rebase-menu)])
  "Rebases from COMMIT, stopping at it to edit it."
  (let ([repository (git-mode:current-repository)])
    (%interactive! repository commit arguments "Type C-c C-c on a commit to edit it, or C-c C-k to abort"
                   (%todo-editor repository 'edit) #t #f #f #f)))

(commands:define-command (rebase-reword-commit [commit (%commit-at-point)] [arguments (transient:arguments rebase-menu)])
  "Rebases from COMMIT, rewording its message."
  (let ([repository (git-mode:current-repository)])
    (%interactive! repository commit arguments "Type C-c C-c on a commit to reword its message, or C-c C-k to abort"
                   (%todo-editor repository 'reword) #f #f #f #f)))

(commands:define-command (rebase-remove-commit [commit (%commit-at-point)] [arguments (transient:arguments rebase-menu)])
  "Rebases from a commit picked in a log, starting on the commit at point, leaving it out."
  (let ([repository (git-mode:current-repository)])
    (%interactive! repository commit arguments "Type C-c C-c on a commit to remove it, or C-c C-k to abort"
                   (%todo-editor repository 'remove) #f #f #t #f)))

(commands:define-command (rebase-autosquash [select (commands:prefix-argument)] [arguments (transient:arguments rebase-menu)])
  "Squashes the fixup and squash commits into their targets, from the merge base with the upstream, or with C-u or no upstream from a commit picked in a log."
  (let* ([repository (git-mode:current-repository)] [upstream (%upstream-of-current repository)]
         [commit (and (not select) upstream (%line repository (list "merge-base" upstream "HEAD")))])
    (%interactive! repository commit (append '("--autosquash" "--keep-empty") arguments)
                   "Type C-c C-c on a commit to squash into it and then rebase as necessary, or C-c C-k to abort" "true" #f #t #f #t)))

(define (%check-rebasing who repository)
  (unless (%rebasing? repository) (error who "No rebase in progress")))

(commands:define-command (rebase-continue [reuse-message (commands:prefix-argument)])
  "Continues the stopped rebase; with C-u, reusing the commit's message as it is."
  (let ([repository (git-mode:current-repository)])
    (%check-rebasing 'git-sequence:rebase-continue repository)
    (when (or (git:unmerged? repository) (%unstaged? repository))
      (error 'git-sequence:rebase-continue "Cannot continue rebase with unstaged changes"))
    (let ([s (%state repository)])
      (when (and (%staged? repository) (eq? (git:sequence-kind s) (git:operation rebase)) (not (git-commit:rewrite-confirmed? repository))
                 (git:sequence-orig-head s))
        (git-commit:check-published! repository (git:sequence-orig-head s) (git-mode:confirmation amend-published))))
    (if reuse-message
        (git-mode:start repository '("rebase" "--continue") (lambda (command) (void)) '(("GIT_EDITOR" . "true")))
        (%sequencer! repository '("rebase" "--continue")))
    (void)))

(commands:define-command (rebase-skip)
  "Skips the commit the rebase stopped at."
  (let ([repository (git-mode:current-repository)])
    (%check-rebasing 'git-sequence:rebase-skip repository)
    (%sequencer! repository '("rebase" "--skip"))))

(commands:define-command (rebase-edit)
  "Opens the stopped rebase's todo list again."
  (let ([repository (git-mode:current-repository)])
    (%check-rebasing 'git-sequence:rebase-edit repository)
    (%sequencer! repository '("rebase" "--edit-todo") (%sequence-editor))))

(commands:define-command (rebase-abort)
  "Aborts the stopped rebase, asking first."
  (let ([repository (git-mode:current-repository)])
    (%check-rebasing 'git-sequence:rebase-abort repository)
    (git-mode:confirm (git-mode:confirmation abort-rebase) "Abort this rebase? ")
    (%sequencer! repository '("rebase" "--abort"))))

(commands:define-command (show-rebase-menu)
  "Shows the rebase menu."
  (%show-menu! rebase-menu))

;;; Cherry-pick and revert

(transient:define-menu cherry-pick-menu "Applying commits here or moving them to another branch."
  (title "Cherry-pick")
  (arguments cherry-pick-arguments)
  (incompatible ("--ff" "-x")))

(transient:define-menu revert-menu "Reverting commits."
  (title "Revert")
  (arguments revert-arguments))

(define (%merge-commit? repository commit) (and (%rev-parse repository (string-append commit "^2")) #t))

(define (%split-range commits)
  (apply append
    (map (lambda (c)
           (let loop ([i 0])
             (cond
               [(fx> (fx+ i 2) (string-length c)) (list c)]
               [(string=? (substring c i (fx+ i 2)) "..") (list (substring c 0 i) (substring c (fx+ i 2) (string-length c)))]
               [else (loop (fx+ i 1))])))
         commits)))

;; As Magit's magit--cherry-pick.
(define (%pick! repository commits arguments revert?)
  (let* ([command (if revert? "revert" "cherry-pick")]
         [merges (filter (lambda (c) (%merge-commit? repository c)) commits)]
         [arguments
          (cond
            [(null? merges) (remp (lambda (a) (%starts? a "--mainline=")) arguments)]
            [(not (= (length merges) (length commits)))
             (error 'git-sequence (string-append "Cannot " command " merge and non-merge commits at once"))]
            [(find (lambda (a) (%starts? a "--mainline=")) arguments) arguments]
            [else (cons (string-append "--mainline=" (number->string (ask:number "Replay merges relative to parent: "))) arguments)])])
    (%sequencer! repository (append (list command) arguments commits))))

(define (%read-picks prompt)
  (let ([selected (reverse (%region-commits))])
    (if (pair? selected) selected (list (git-mode:read-other-branch-or-commit prompt)))))

(commands:define-command (cherry-pick [commits (%read-picks "Cherry-pick")] [arguments (transient:arguments cherry-pick-menu)])
  "Picks COMMITS onto the current branch, the region's commits oldest first, or one asked for."
  (let ([repository (git-mode:current-repository)])
    (%pick! repository (%split-range commits) arguments #f)))

(commands:define-command (cherry-apply [commits (%read-picks "Apply changes from commit")] [arguments (transient:arguments cherry-pick-menu)])
  "Applies the changes of COMMITS to the working tree and index without committing."
  (let ([repository (git-mode:current-repository)])
    (%pick! repository (%split-range commits) (cons "--no-commit" (remove "--ff" arguments)) #f)))

(define (%count-cherries n singular plural) (if (= n 1) singular (format plural n)))

;; As Magit's magit--cherry-move-read-args: commits moved away must be
;; this branch's, and harvested ones another's.
(define (%move-commits verb away? allow-detached?)
  (let* ([repository (git-mode:current-repository)]
         [selected (reverse (%region-commits))]
         [commits (if (pair? selected)
                      selected
                      (list ((if away? git-mode:read-branch-or-commit git-mode:read-other-branch-or-commit)
                             (string-append (string (char-upcase (string-ref verb 0))) (substring verb 1 (string-length verb)) " cherry"))))]
         [current (or (%current-branch repository) (and allow-detached? (%rev-parse repository "HEAD")))])
    (unless current (error 'git-sequence (string-append "Cannot " verb " cherries while HEAD is detached")))
    (let ([reachable? (%ancestor? repository (car commits) current)])
      (cond
        [(and (not away?) reachable?) (error 'git-sequence (string-append "Cannot " verb " cherries that are reachable from HEAD"))]
        [(and away? (not reachable?)) (error 'git-sequence (string-append "Cannot " verb " cherries that are not reachable from HEAD"))]))
    ;; Named once, as HEAD moves to the branch they go to.
    (map (lambda (c) (or (%rev-parse repository (string-append c "^{commit}")) c)) commits)))

(define (%local-names repository) (map git:branch-name (git:branches repository "refs/heads")))

;; As Magit's magit--cherry-move.
(define (%move! repository commits source destination arguments start checkout-destination?)
  (let ([current (%current-branch repository)])
    (%steps repository
      (lambda ()
        (unless (member destination (%local-names repository))
          (git-mode:run repository (list "branch" destination start))
          (git-branches:choose-upstream! repository destination start))
        (unless (equal? destination current)
          (git-mode:run repository (list "checkout" destination)))
        (if source
            (git-mode:start repository (append '("cherry-pick") arguments commits)
              (lambda (command)
                (when (eqv? (git:command-exit command) 0)
                  (%in-task (lambda () (%take-off! repository commits source destination checkout-destination?)))))
              (%editor))
            (%pick! repository commits arguments #f))))
    (void)))

(define (%in-task thunk) (call-as-owner %self (lambda () (spawn-task (lambda (restore) (thunk))))))

(define (%take-off! repository commits source destination checkout-destination?)
  (let* ([tip (car (last-pair commits))] [keep (string-append (car commits) "^")]
         [source-ref (if (member source (%local-names repository)) (string-append "refs/heads/" source) source)])
    (%steps repository
      (lambda ()
        (cond
          [(equal? (%rev-parse repository tip) (%rev-parse repository source))
           (git-mode:run repository (list "update-ref" "-m" (string-append "reset: moving to " keep) source-ref keep tip))
           (unless checkout-destination? (git-mode:run repository (list "checkout" source)))]
          [else
           (git-mode:run repository (list "checkout" source))
           (git-mode:start repository (list "-c" "core.commentChar=#" "rebase" "-i" keep)
             (lambda (command)
               (when (and checkout-destination? (eqv? (git:command-exit command) 0))
                 (%in-task (lambda () (%steps repository (lambda () (git-mode:run repository (list "checkout" destination))))))))
             (with-editor:procedure-environment "GIT_SEQUENCE_EDITOR" (%dropping repository commits)))])))))

(define (%dropping repository commits)
  (let ([fulls (map (lambda (c) (%rev-parse repository (string-append c "^{commit}"))) commits)])
    (lambda (path)
      (let ([lines (git:parse-todo (call-with-port (open-file-input-port path) get-bytevector-all) #\#)])
        (call-with-port (open-file-output-port path (file-options no-fail))
          (lambda (p)
            (put-bytevector p
              (git:write-todo
                (filter (lambda (l) (not (and (equal? (git:todo-line-action l) "pick") (git:todo-line-target l)
                                              (exists (lambda (f) (%starts? f (git:todo-line-target l))) fulls))))
                        lines)
                #\#))))))))

(commands:define-command (cherry-harvest [commits (%move-commits "harvest" #f #f)] [arguments (transient:arguments cherry-pick-menu)])
  "Moves COMMITS from another branch onto the current one, removing them from that branch."
  (let* ([repository (git-mode:current-repository)]
         [containing (filter (lambda (b) (%ancestor? repository (car commits) b)) (%local-names repository))]
         [source (case (length containing)
                   [(0) #f]
                   [(1) (car containing)]
                   [else (ask:choice (%count-cherries (length commits) "Remove 1 cherry from branch: " "Remove ~a cherries from branch: ")
                                     (map (lambda (b) (cons b b)) containing))])])
    (%move! repository commits source (%current-branch repository) arguments #f #t)))

(commands:define-command (cherry-donate [commits (%move-commits "donate" #t #t)] [arguments (transient:arguments cherry-pick-menu)])
  "Moves COMMITS from the current branch onto another existing branch, removing them here."
  (let* ([repository (git-mode:current-repository)] [current (or (%current-branch repository) (%rev-parse repository "HEAD"))]
         [names (remove current (append (%local-names repository) (git:remote-branches repository)))]
         [branch (ask:choice (%count-cherries (length commits) "Move 1 cherry to branch: " "Move ~a cherries to branch: ")
                             (map (lambda (b) (cons b b)) names))])
    (%move! repository commits current branch arguments #f #f)))

(define (%spin-arguments verb)
  (let* ([commits (%move-commits verb #t #f)] [repository (git-mode:current-repository)]
         [name+start (git-branches:read-new-branch (format "Create branch from ~a cherries" (length commits)) (%upstream-of-current repository))])
    (list commits name+start)))

(commands:define-command (cherry-spinout [commits+branch (%spin-arguments "spinout")] [arguments (transient:arguments cherry-pick-menu)])
  "Moves the commits to a new branch, removing them from the current one, which stays current."
  (let ([repository (git-mode:current-repository)] [commits (car commits+branch)] [name+start (cadr commits+branch)])
    (%move! repository commits (%current-branch repository) (car name+start) arguments (cadr name+start) #f)))

(commands:define-command (cherry-spinoff [commits+branch (%spin-arguments "spinoff")] [arguments (transient:arguments cherry-pick-menu)])
  "Moves the commits to a new branch, removing them from the current one, and checks the new one out."
  (let ([repository (git-mode:current-repository)] [commits (car commits+branch)] [name+start (cadr commits+branch)])
    (%move! repository commits (%current-branch repository) (car name+start) arguments (cadr name+start) #t)))

(define (%check-sequencing who repository)
  (unless (%sequencing? repository) (error who "No cherry-pick or revert in progress")))

(define (%sequencer-command repository) (if (%kind? repository (git:operation revert)) "revert" "cherry-pick"))

(commands:define-command (sequencer-continue)
  "Continues the stopped cherry-pick or revert."
  (let ([repository (git-mode:current-repository)])
    (%check-sequencing 'git-sequence:sequencer-continue repository)
    (when (git:unmerged? repository) (error 'git-sequence:sequencer-continue "Cannot continue due to unresolved conflicts"))
    (%sequencer! repository (list (%sequencer-command repository) "--continue"))))

(commands:define-command (sequencer-skip)
  "Skips the commit the cherry-pick or revert stopped at, resetting the working tree to HEAD first."
  (let ([repository (git-mode:current-repository)])
    (%check-sequencing 'git-sequence:sequencer-skip repository)
    (%steps repository
      (lambda ()
        (git-mode:run repository '("reset" "--hard"))
        (commands:run sequencer-continue)))))

(commands:define-command (sequencer-abort)
  "Aborts the stopped cherry-pick or revert, asking first."
  (let ([repository (git-mode:current-repository)])
    (%check-sequencing 'git-sequence:sequencer-abort repository)
    (if (%kind? repository (git:operation revert))
        (git-mode:confirm (git-mode:confirmation abort-revert) "Really abort revert? ")
        (git-mode:confirm (git-mode:confirmation abort-cherry-pick) "Really abort cherry-pick? "))
    (%sequencer! repository (list (%sequencer-command repository) "--abort"))))

(define (%read-reverts prompt)
  (let ([selected (%region-commits)])
    (if (pair? selected) selected (list (git-mode:read-branch-or-commit prompt)))))

(commands:define-command (revert [commits (%read-reverts "Revert commit")] [arguments (transient:arguments revert-menu)])
  "Reverts COMMITS with new commits, the region's commits or one asked for."
  (%pick! (git-mode:current-repository) (%split-range commits) arguments #t))

(commands:define-command (revert-no-commit [commits (%read-reverts "Revert changes")] [arguments (transient:arguments revert-menu)])
  "Reverts the changes of COMMITS in the working tree and index without committing."
  (%pick! (git-mode:current-repository) (%split-range commits) (cons "--no-commit" arguments) #t))

(commands:define-command (show-cherry-pick-menu)
  "Shows the cherry-pick menu."
  (%show-menu! cherry-pick-menu))

(commands:define-command (show-revert-menu)
  "Shows the revert menu."
  (%show-menu! revert-menu))

;;; Reset, as Magit's magit-reset.el

(transient:define-menu reset-menu "Resetting HEAD, the index or the working tree, and undoing moves of HEAD."
  (title "Reset"))

(define (%reset-prompt repository format-string)
  (format format-string (or (%current-branch repository) "detached head")))

;; As Magit's magit-reset-internal: a reset that drops HEAD's commit,
;; but for a hard one, keeps its message first.
(define (%reset! repository mode commit path)
  (when (and (not (member mode '("--hard" #f)))
             (equal? (%rev-parse repository commit) (%rev-parse repository "HEAD~")))
    (git-commit:remember-message! (utf8->string (git:query repository '("show" "-s" "--format=%B" "HEAD")))))
  (%steps repository (lambda () (git-mode:run repository (append '("reset") (if mode (list mode) '()) (list commit "--") (if path (list path) '()))))))

(define-syntax define-reset
  (syntax-rules ()
    [(_ name doc mode format-string)
     (commands:define-command (name [commit (git-mode:read-branch-or-commit (%reset-prompt (git-mode:current-repository) format-string))])
       doc
       (%reset! (git-mode:current-repository) mode commit #f))]))

(define-reset reset-mixed "Resets HEAD and the index to COMMIT, git reset --mixed." "--mixed" "Reset ~a to")
(define-reset reset-soft "Resets HEAD to COMMIT, git reset --soft." "--soft" "Soft reset ~a to")
(define-reset reset-hard "Resets HEAD, the index and the working tree to COMMIT, git reset --hard." "--hard" "Hard reset ~a to")
(define-reset reset-keep "Resets HEAD and the index to COMMIT, keeping uncommitted changes, git reset --keep." "--keep" "Reset ~a to")

(commands:define-command (reset-index [commit (git-mode:read-branch-or-commit "Reset index to")])
  "Resets the index to COMMIT, git reset COMMIT -- ., leaving HEAD and the working tree."
  (%reset! (git-mode:current-repository) #f commit "."))

(commands:define-command (reset-worktree [commit (git-mode:read-branch-or-commit "Reset worktree to")])
  "Writes COMMIT's files into the working tree, leaving HEAD and the index."
  (let ([repository (git-mode:current-repository)])
    (%steps repository (lambda () (git:reset-worktree repository commit)))
    (git-mode:refresh-repository repository)))

(define (%read-quick-reset)
  (let ([repository (git-mode:current-repository)])
    (git-mode:read-branch-or-commit (%reset-prompt repository (if (commands:prefix-argument) "Hard reset ~a to" "Reset ~a to")))))

(commands:define-command (reset-quickly [commit (%read-quick-reset)] [hard (commands:prefix-argument)])
  "Resets HEAD and the index to COMMIT, git reset --mixed; with C-u, the working tree too, --hard."
  (%reset! (git-mode:current-repository) (if hard "--hard" "--mixed") commit #f))

(commands:define-command (show-reset-menu)
  "Shows the reset menu."
  (%show-menu! reset-menu))

;;; Undo and redo through the reflog, after lazygit's z and Z

(define-record-type %action
  (sealed #t)
  (fields kind from to from-branch to-branch subject))

(define %undo-mark "[tuna undo]")

(define %redo-mark "[tuna redo]")

(define (%words s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (if (fx< start i) (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\space) (loop (fx+ i 1) (fx+ i 1) (if (fx< start i) (cons (substring s start i) acc) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%reflog repository)
  (map (lambda (l)
         (let ([tab (let find ([i 0]) (if (char=? (string-ref l i) #\tab) i (find (fx+ i 1))))])
           (cons (substring l 0 tab) (substring l (fx+ tab 1) (string-length l)))))
       (git:output-lines (git:query repository '("log" "-g" "-n200" "--format=%H%x09%gs" "HEAD" "--")))))

;; The undo entry's form, after its mark, says how its action was
;; undone, which redo repeats the other way.
(define (%undo-form subject)
  (let ([rest (%words (substring subject (string-length %undo-mark) (string-length subject)))])
    (and (pair? rest)
         (let* ([w (car rest)] [n (string-length w)])
           (string->symbol (if (and (fx> n 0) (char=? (string-ref w (fx- n 1)) #\:)) (substring w 0 (fx- n 1)) w))))))

(define (%classify subject from to finish)
  (cond
    [(%starts? subject "checkout: moving from ")
     (let ([w (%words (substring subject 22 (string-length subject)))])
       (and (fx= (length w) 3) (make-%action 'checkout from to (car w) (caddr w) subject)))]
    [(%starts? subject "commit (initial)") (make-%action 'initial from to #f #f subject)]
    [(or (%starts? subject "commit (merge)") (%starts? subject "merge ") (%starts? subject "pull")
         (%starts? subject "cherry-pick") (%starts? subject "revert"))
     (make-%action 'keep from to #f #f subject)]
    [(%starts? subject "commit") (make-%action 'commit from to #f #f subject)]
    [(%starts? subject "reset: moving to") (make-%action 'reset from to #f #f subject)]
    [else #f]))

(define (%rebase-start? subject)
  (or (%starts? subject "rebase (start)") (%starts? subject "rebase -i (start)") (%starts? subject "pull --rebase (start)")))

(define (%rebase-end? subject)
  (or (%starts? subject "rebase (finish)") (%starts? subject "rebase -i (finish)") (%starts? subject "pull --rebase (finish)")
      (%starts? subject "rebase (abort)") (%starts? subject "rebase -i (abort)")))

;; As lazygit's parseReflogForActions, which counts undo entries to
;; skip as many actions; the forms the undos recorded go with them, so
;; a redo repeats its undo the other way.
(define (%walk repository visit)
  (let loop ([entries (%reflog repository)] [count 0] [forms '()] [redos 0] [finish #f])
    (if (null? entries)
        #f
        (let* ([entry (car entries)] [to (car entry)] [subject (cdr entry)]
               [from (and (pair? (cdr entries)) (car (cadr entries)))])
          (cond
            [finish
             (if (%rebase-start? subject)
                 (let ([a (make-%action 'keep from finish #f #f subject)])
                   (if (equal? from finish)
                       (loop (cdr entries) count forms redos #f)
                       (or (visit a count (and (pair? forms) (car (last-pair forms))))
                           (loop (cdr entries) (fx- count 1) (if (pair? forms) (list-head forms (fx- (length forms) 1)) forms) redos #f))))
                 (loop (cdr entries) count forms redos finish))]
            [(%starts? subject %undo-mark)
             (if (fx> redos 0)
                 (loop (cdr entries) (fx+ count 1) forms (fx- redos 1) #f)
                 (loop (cdr entries) (fx+ count 1) (append forms (list (%undo-form subject))) redos #f))]
            [(%starts? subject %redo-mark) (loop (cdr entries) (fx- count 1) forms (fx+ redos 1) #f)]
            [(%rebase-end? subject) (loop (cdr entries) count forms redos to)]
            [(%rebase-start? subject) (visit (make-%action 'rebasing from to #f #f subject) count #f)]
            [(%classify subject from to finish)
             => (lambda (a)
                  (if (and (not (eq? (%action-kind a) 'initial)) (equal? from to))
                      (loop (cdr entries) count forms redos #f)
                      (or (visit a count (and (pair? forms) (car (last-pair forms))))
                          (loop (cdr entries) (fx- count 1) (if (pair? forms) (list-head forms (fx- (length forms) 1)) forms) redos #f))))]
            [else (loop (cdr entries) count forms redos #f)])))))

(define (%in-progress-kind repository)
  (let ([s (%state repository)])
    (and s (let ([kind (git:sequence-kind s)])
             (if (eq? kind (git:operation rebase-apply)) "rebase" (symbol->string kind))))))

(define (%short repository commit) (%line repository (list "rev-parse" "--short" commit)))

(define (%run-marked! repository mark form arguments)
  (git-mode:start repository arguments (lambda (command) (void))
                  (list (cons "GIT_REFLOG_ACTION" (if form (string-append mark " " (symbol->string form)) mark)))))

;; The paths a reset from FROM to TO changed, and what the working tree
;; and the index hold of them, tell its mode: a mixed or soft reset left
;; FROM's files, a hard or keep reset TO's; the index tells soft, which
;; kept FROM's, from mixed.
(define (%blob repository revision path) (%line repository (list "rev-parse" "-q" "--verify" (string-append revision ":" path))))

(define (%worktree-blob repository path)
  (let ([full (string-append (git:repository-root repository) path)])
    (and (file-exists? full) (%line repository (list "hash-object" "--" path)))))

(define (%reset-form repository from to)
  (let* ([paths (git:output-lines (git:query repository (list "diff" "--name-only" to from "--")))]
         [worktree (map (lambda (p) (%worktree-blob repository p)) paths)]
         [index (map (lambda (p) (%blob repository "" p)) paths)]
         [at (lambda (rev) (map (lambda (p) (%blob repository rev p)) paths))])
    (cond
      [(equal? worktree (at from)) (values (if (equal? index (at from)) 'soft 'mixed) paths)]
      [(equal? worktree (at to)) (values 'keep paths)]
      [else
       (error 'git-sequence:undo
         (string-append "Cannot undo the reset: "
                        (fold-right (lambda (p acc) (if (string=? acc "") p (string-append p ", " acc))) ""
                                    (filter (lambda (p) (let ([w (%worktree-blob repository p)]) (not (or (equal? w (%blob repository from p)) (equal? w (%blob repository to p))))))
                                            paths))
                        " changed since"))])))

;; A mixed form resets the paths' index entries first, which moves no
;; HEAD and so writes no reflog entry, then HEAD alone, whose entry
;; carries the form.
(define (%reset-by! repository mark form target paths)
  (case form
    [(soft) (%run-marked! repository mark form (list "reset" "--soft" target))]
    [(mixed)
     (%steps repository
       (lambda ()
         (unless (null? paths) (git-mode:run repository (append (list "reset" "-q" target "--") paths)))
         (%run-marked! repository mark form (list "reset" "--soft" target))))]
    [else (%run-marked! repository mark form (list "reset" "--keep" target))]))

(define (%ask! who question)
  (unless (ask:y-or-n? question) (error who "Abort")))

(define (%check-not-stopped who repository)
  (let ([kind (%in-progress-kind repository)])
    (when kind (error who (string-append "Undo waits until the " kind " ends: finish or abort it first")))))

(commands:define-command (undo)
  "Undoes the last move of HEAD the reflog records that no undo has undone: a commit, a reset, a merge, a pull, a cherry-pick, a revert, a rebase or a checkout."
  (let ([repository (git-mode:current-repository)])
    (%check-not-stopped 'git-sequence:undo repository)
    (or (%walk repository
          (lambda (a count form)
            (and (fx= count 0)
                 (begin
                   (case (%action-kind a)
                     [(initial) (error 'git-sequence:undo "Nothing to undo: the first commit has no earlier state")]
                     [(rebasing) (error 'git-sequence:undo "Undo waits until the rebase ends: finish or abort it first")]
                     [(checkout)
                      (%ask! 'git-sequence:undo (string-append "Undo checkout? Checks " (%action-from-branch a) " out again. "))
                      (%run-marked! repository %undo-mark 'checkout (list "checkout" (%action-from-branch a)))]
                     [(commit)
                      (%ask! 'git-sequence:undo (string-append "Undo \"" (%action-subject a) "\"? HEAD goes back to "
                                                                (%short repository (%action-from a)) ", its changes staged. "))
                      (%run-marked! repository %undo-mark 'soft (list "reset" "--soft" (%action-from a)))]
                     [(reset)
                      (let-values ([(form paths) (%reset-form repository (%action-from a) (%action-to a))])
                        (%ask! 'git-sequence:undo (string-append "Undo \"" (%action-subject a) "\"? HEAD goes back to "
                                                                  (%short repository (%action-from a)) ". "))
                        (%reset-by! repository %undo-mark form (%action-from a) paths))]
                     [else
                      (%ask! 'git-sequence:undo (string-append "Undo \"" (%action-subject a) "\"? HEAD goes back to "
                                                                (%short repository (%action-from a)) ". "))
                      (%run-marked! repository %undo-mark 'keep (list "reset" "--keep" (%action-from a)))])
                   #t))))
        (ask:message "Nothing to undo"))))

(commands:define-command (redo)
  "Redoes the last undo, the way its form recorded in the reflog says."
  (let ([repository (git-mode:current-repository)])
    (%check-not-stopped 'git-sequence:redo repository)
    (or (%walk repository
          (lambda (a count form)
            (cond
              [(fx= count 0) (ask:message "Nothing to redo") #t]
              [(fx> count 1) #f]
              [else
               (case (%action-kind a)
                 [(checkout) (%run-marked! repository %redo-mark #f (list "checkout" (%action-to-branch a)))]
                 [else
                  (let ([paths (git:output-lines (git:query repository (list "diff" "--name-only" (%action-from a) (%action-to a) "--")))])
                    (%reset-by! repository %redo-mark (or form 'keep) (%action-to a) paths))])
               #t])))
        (ask:message "Nothing to redo"))))

;;; The todo buffer, as Magit's git-rebase.el

(tables:define-table todo-keymap "Keys in a rebase's todo buffer.")

(hooks:define-hook todo-mode-hook "Called in each todo buffer as its mode is set.")

(modes:define-major-mode todo-mode
  (parent modes:special)
  (lighter "Git Rebase")
  (keymap todo-keymap)
  (hook todo-mode-hook)
  (plugin-only #t))

(buffers:define-layer %todo-protected (read-only) (sticky both))

(buffers:define-layer %todo-faces)

(define %todo-chars (make-weak-eq-hashtable))

;; Read once, as the todo opens, since each line is read with it.
(define (%todo-char b) (eq-hashtable-ref %todo-chars b #\#))

(define (%read-todo-char! b)
  (let* ([path (files:path b)]
         [repository (and path (git:find-repository (path-parent (path-parent (path-parent path)))))])
    (eq-hashtable-set! %todo-chars b (if repository (git:comment-char repository) #\#))))

(define (%todo-file? path)
  (and (string? path)
       (let ([n (string-length path)] [suffix "/git-rebase-todo"])
         (and (fx>= n (string-length suffix)) (string=? (substring path (fx- n (string-length suffix)) n) suffix)
              (let loop ([i 0]) (and (fx<= (fx+ i 6) n) (or (string=? (substring path i (fx+ i 6)) "/.git/") (loop (fx+ i 1)))))))))

(define (%choose-todo-mode buffer name)
  (and (%todo-file? (files:path buffer)) todo-mode))

(define (%doc b) (buffers:document b))

(define (%line-count b) (let ([doc (%doc b)]) (document:line doc (fx- (document:length doc) 1))))

;; The first line starts with the buffer's root, which is no text.
(define (%line-start b line)
  (let* ([doc (%doc b)] [p (document:line-start doc line)])
    (if (and (fx< p (document:length doc)) (document:node? (document:token doc p))) (fx+ p 1) p)))

(define (%line-end b line)
  (if (fx< line (%line-count b)) (fx- (%line-start b (fx+ line 1)) 1) (fx- (document:length (%doc b)) 1)))

(define (%line-text b line) (document:text (%doc b) (%line-start b line) (%line-end b line)))

(define (%parsed b line)
  (car (git:parse-todo (string->utf8 (string-append (%line-text b line) "\n")) (%todo-char b))))

(define (%edit! b thunk) (buffers:with-read-only-inhibited b (thunk)))

(define (%set-line! b line text)
  (%edit! b (lambda () (buffers:replace! b (%line-start b line) (%line-end b line) text)))
  (%paint-todo! b))

(define (%todo-text l b) (let ([s (utf8->string (git:write-todo (list l) (%todo-char b)))]) (substring s 0 (fx- (string-length s) 1))))

(define (%view-line view) (document:line (%doc (views:buffer view)) (views:point view)))

(define (%region-lines view)
  (let ([m (views:mark view)] [p (views:point view)] [doc (%doc (views:buffer view))])
    (if (and m (not (fx= m p)))
        (let* ([lo (fxmin m p)] [hi (fxmax m p)] [first (document:line doc lo)] [last (document:line doc hi)])
          (iota* first (if (and (fx> last first) (fx= hi (document:line-start doc last))) (fx- last 1) last)))
        (list (document:line doc p)))))

(define (iota* from to) (if (fx> from to) '() (cons from (iota* (fx+ from 1) to))))

(define (%go-to-line! view line)
  (views:set-point! view (%line-start (views:buffer view) (fxmin line (%line-count (views:buffer view))))))

(define (%todo-view who)
  (let ([v (views:command-view who)])
    (unless (eq? (modes:major-mode (views:buffer v)) todo-mode) (error who "Not in a todo buffer"))
    v))

;; As git-rebase-set-action.
(define (%set-action! who action)
  (let* ([v (%todo-view who)] [b (views:buffer v)] [lines (%region-lines v)])
    (for-each
      (lambda (line)
        (let ([l (%parsed b line)])
          (when (and (git:todo-line-action l) (eq? (git:todo-line-kind l) (git:todo-kind commit)) (not (git:todo-line-comment? l)))
            (%set-line! b line (%todo-text (git:todo-line action #f (git:todo-line-target l) (git:todo-line-trailer l)) b)))))
      lines)
    (if (pair? (cdr lines))
        (editing:clear-marks! v)
        (when (todo-advance?) (%go-to-line! v (fx+ (car lines) 1))))))

(define-syntax define-todo-action
  (syntax-rules ()
    [(_ name who action doc)
     (commands:define-command (name) doc (%set-action! 'who action))]))

(define-todo-action todo-pick git-sequence:todo-pick "pick" "Makes the commit line, or those of the region, pick: use the commit.")
(define-todo-action todo-drop git-sequence:todo-drop "drop" "Makes the commit line drop: remove the commit.")
(define-todo-action todo-reword git-sequence:todo-reword "reword" "Makes the commit line reword: use the commit, editing its message.")
(define-todo-action todo-edit git-sequence:todo-edit "edit" "Makes the commit line edit: use the commit, stopping to amend it.")
(define-todo-action todo-squash git-sequence:todo-squash "squash" "Makes the commit line squash: meld it into the previous commit.")
(define-todo-action todo-squish git-sequence:todo-squish "fixup -c" "Makes the commit line fixup -c: meld it into the previous commit, taking its message and opening the editor.")
(define-todo-action todo-fixup git-sequence:todo-fixup "fixup" "Makes the commit line fixup: meld it into the previous commit, dropping its message.")
(define-todo-action todo-alter git-sequence:todo-alter "fixup -C" "Makes the commit line fixup -C: meld it into the previous commit, taking its message.")

(commands:define-command (todo-kill-line)
  "Comments the line out, or the region's lines, or uncomments them."
  (let* ([v (%todo-view 'git-sequence:todo-kill-line)] [b (views:buffer v)] [lines (%region-lines v)])
    (for-each
      (lambda (line)
        (let ([l (%parsed b line)])
          (when (git:todo-line-action l)
            (%set-line! b line (%todo-text ((if (git:todo-line-comment? l) git:todo-line git:commented-todo-line)
                                            (git:todo-line-action l) (git:todo-line-options l) (git:todo-line-target l) (git:todo-line-trailer l))
                                           b)))))
      lines)
    (if (pair? (cdr lines))
        (editing:clear-marks! v)
        (when (todo-advance?) (%go-to-line! v (fx+ (car lines) 1))))))

(define (%step-line? b line) (and (fx<= 1 line (%line-count b)) (git:todo-line-action (%parsed b line)) #t))

;; As git-rebase-move-line-up and -down: lines move among the steps,
;; never past the first line or into the comments below them.
(define (%move-lines! who n)
  (let ([v (%todo-view who)])
    (let loop ([k (abs n)])
      (unless (fx= k 0)
        (let* ([b (views:buffer v)] [lines (%region-lines v)] [first (car lines)] [last (car (last-pair lines))]
               [other (if (> n 0) (fx+ last 1) (fx- first 1))])
          (when (and (fx>= other 1) (%step-line? b other) (for-all (lambda (l) (%step-line? b l)) lines))
            (let* ([texts (map (lambda (l) (%line-text b l)) lines)] [moved (%line-text b other)]
                   [point-line (%view-line v)] [mark-line (and (views:mark v) (document:line (%doc b) (views:mark v)))]
                   [new (if (> n 0) (append (list moved) texts) (append texts (list moved)))]
                   [from (fxmin first other)] [to (fxmax last other)])
              (%edit! b (lambda () (buffers:replace! b (%line-start b from) (%line-end b to)
                                                     (fold-right (lambda (t acc) (if (string=? acc "") t (string-append t "\n" acc))) "" new))))
              (%paint-todo! b)
              (let ([shift (if (> n 0) 1 -1)])
                (views:set-point! v (%line-start b (fx+ point-line shift)))
                (when (and mark-line (pair? (cdr lines))) (views:set-mark! v (%line-start b (fx+ mark-line shift)))))
              (loop (fx- k 1)))))))
    (void)))

(commands:define-command (todo-move-line-up [n (commands:prefix-number)])
  "Moves the line at point, or the region's lines, up past the step above."
  (%move-lines! 'git-sequence:todo-move-line-up (- n)))

(commands:define-command (todo-move-line-down [n (commands:prefix-number)])
  "Moves the line at point, or the region's lines, down past the step below."
  (%move-lines! 'git-sequence:todo-move-line-down n))

;; As git-rebase-exec and its kin: on a line of that action, edit it; else
;; insert one below; C-u always inserts; an empty answer removes it.
(define (%line-action! who action read)
  (let* ([v (%todo-view who)] [b (views:buffer v)] [line (%view-line v)] [l (%parsed b line)]
         [same? (and (not (commands:prefix-argument)) (equal? (git:todo-line-action l) action))]
         [value (read (and same? l))])
    (cond
      [(and same? (string=? value "")) (%edit! b (lambda () (buffers:replace! b (%line-start b line) (fxmin (fx+ (%line-end b line) 1) (fx- (document:length (%doc b)) 1)) ""))) (%paint-todo! b)]
      [same? (%set-line! b line (string-append action " " value))]
      [(string=? value "") (void)]
      [else
       (%edit! b (lambda () (buffers:replace! b (%line-end b line) (%line-end b line) (string-append "\n" action (if (string=? value "") "" (string-append " " value))))))
       (%paint-todo! b)
       (%go-to-line! v (fx+ line 1))])))

(commands:define-command (todo-exec)
  "Inserts an exec line below, or edits the exec line at point."
  (%line-action! 'git-sequence:todo-exec "exec" (lambda (l) (ask:line "Execute: " (if l (git:todo-line-target l) "")))))

(define (%labels b)
  (filter values (map (lambda (line) (let ([l (%parsed b line)]) (and (equal? (git:todo-line-action l) "label") (git:todo-line-target l))))
                      (iota* 1 (%line-count b)))))

(commands:define-command (todo-label)
  "Inserts a label line below, or edits the label line at point."
  (%line-action! 'git-sequence:todo-label "label" (lambda (l) (ask:line "Label: " (if l (git:todo-line-target l) "")))))

(commands:define-command (todo-reset)
  "Inserts a reset line, to a label of the buffer, below, or edits the one at point."
  (let ([b (views:buffer (%todo-view 'git-sequence:todo-reset))])
    (%line-action! 'git-sequence:todo-reset "reset"
      (lambda (l) (ask:line-with-candidates "Label: " (%labels b) (and l (git:todo-line-target l)))))))

(commands:define-command (todo-update-ref)
  "Inserts an update-ref line below, or edits the one at point."
  (let ([repository (git-mode:find-current-repository)])
    (%line-action! 'git-sequence:todo-update-ref "update-ref"
      (lambda (l) (ask:line-with-candidates "Ref: " (if repository (git:output-lines (git:query repository '("for-each-ref" "--format=%(refname)" "refs/heads"))) '())
                                            (and l (git:todo-line-target l)))))))

(commands:define-command (todo-merge)
  "Inserts a merge line, of a label of the buffer, below, or edits the one at point."
  (let ([b (views:buffer (%todo-view 'git-sequence:todo-merge))])
    (%line-action! 'git-sequence:todo-merge "merge"
      (lambda (l) (ask:line-with-candidates "Merge: " (%labels b) (and l (git:todo-line-target l)))))))

(commands:define-command (todo-merge-toggle-editmsg)
  "Toggles a merge line's -c and -C, which decide whether the message is edited."
  (let* ([v (%todo-view 'git-sequence:todo-merge-toggle-editmsg)] [b (views:buffer v)] [line (%view-line v)] [l (%parsed b line)]
         [options (git:todo-line-options l)])
    (when (and (equal? (git:todo-line-action l) "merge") options)
      (%set-line! b line (%todo-text (git:todo-line "merge" (string-append (if (%starts? options "-C") "-c" "-C") (substring options 2 (string-length options)))
                                                    (git:todo-line-target l) (git:todo-line-trailer l))
                                     b)))))

(define (%bare! who action)
  (let* ([v (%todo-view who)] [b (views:buffer v)] [line (%view-line v)] [l (%parsed b line)])
    (if (and (not (commands:prefix-argument)) (equal? (git:todo-line-action l) action) (git:todo-line-comment? l))
        (%set-line! b line action)
        (begin
          (%edit! b (lambda () (buffers:replace! b (%line-end b line) (%line-end b line) (string-append "\n" action))))
          (%paint-todo! b)
          (%go-to-line! v (fx+ line 1))))))

(commands:define-command (todo-break)
  "Inserts a break line below, or uncomments the one at point; C-u inserts another."
  (%bare! 'git-sequence:todo-break "break"))

(commands:define-command (todo-noop)
  "Inserts a noop line below, or uncomments the one at point; C-u inserts another."
  (%bare! 'git-sequence:todo-noop "noop"))

(commands:define-command (todo-insert [revision (ask:line "Insert revision: ")])
  "Inserts a pick line for REVISION below."
  (let* ([v (%todo-view 'git-sequence:todo-insert)] [b (views:buffer v)] [line (%view-line v)]
         [repository (git-mode:find-current-repository)]
         [found (and repository (%line repository (list "log" "-1" "--format=%h %s" revision "--")))])
    (unless found (error 'git-sequence:todo-insert "Unknown revision"))
    (%edit! b (lambda () (buffers:replace! b (%line-end b line) (%line-end b line) (string-append "\npick " found))))
    (%paint-todo! b)
    (%go-to-line! v (fx+ line 1))))

(define (%line-commit who)
  (let* ([v (%todo-view who)] [b (views:buffer v)] [l (%parsed b (%view-line v))])
    (or (and (git:todo-line-action l) (eq? (git:todo-line-kind l) (git:todo-kind commit)) (git:todo-line-target l))
        (error who "No commit on this line"))))

(commands:define-command (todo-show-commit)
  "Shows the commit of the line at point and selects its view."
  (let* ([commit (%line-commit 'git-sequence:todo-show-commit)] [repository (git-mode:current-repository)])
    (layout:select! (layout:display-buffer (git-diff:show-revision repository commit (git:diff-arguments))))))

(commands:define-command (todo-show-or-scroll-up)
  "Shows the commit of the line at point in another view, or scrolls it up when shown."
  (git-diff:show-or-scroll-revision! (git-mode:current-repository) (%line-commit 'git-sequence:todo-show-or-scroll-up) 'up))

(commands:define-command (todo-show-or-scroll-down)
  "Shows the commit of the line at point in another view, or scrolls it down when shown."
  (git-diff:show-or-scroll-revision! (git-mode:current-repository) (%line-commit 'git-sequence:todo-show-or-scroll-down) 'down))

(commands:define-command (todo-undo [n (commands:prefix-number)])
  "Undoes the last change of the todo, though the buffer is read-only."
  (let ([b (views:buffer (%todo-view 'git-sequence:todo-undo))])
    (%edit! b (lambda () (commands:run undo:undo n)))
    (%paint-todo! b)))

(define (%paint-todo! b)
  (let ([doc (%doc b)] [spans '()])
    (for-each
      (lambda (line)
        (let* ([s (%line-start b line)] [text (%line-text b line)] [l (%parsed b line)])
          (cond
            [(and (git:todo-line-action l) (not (git:todo-line-comment? l)))
             (let* ([action (git:todo-line-action l)] [n (string-length action)])
               (set! spans (cons (list s (fx+ s (fxmin n (string-length text))) (list (cons 'face (if (equal? action "drop") "git-sequence.drop" "git-sequence.action")))) spans))
               (let ([t (git:todo-line-target l)])
                 (when (and t (eq? (git:todo-line-kind l) (git:todo-kind commit)))
                   (let ([at (let find ([i n]) (cond [(fx> (fx+ i (string-length t)) (string-length text)) #f]
                                                     [(string=? (substring text i (fx+ i (string-length t))) t) i]
                                                     [else (find (fx+ i 1))]))])
                     (when at (set! spans (cons (list (fx+ s at) (fx+ s at (string-length t)) (list (cons 'face "git-status.hash"))) spans)))))))]
            [(and (fx> (string-length text) 0) (char=? (string-ref text 0) (%todo-char b)))
             (set! spans (cons (list s (fx+ s (string-length text)) (list (cons 'face faces:comment))) spans))])))
      (iota* 1 (%line-count b)))
    (buffers:set-spans! (buffers:layer b %todo-faces) 0 (document:length doc) (reverse spans))
    (buffers:set-spans! (buffers:layer b %todo-protected) 0 (document:length doc) (list (list 0 (document:length doc) '())))))

;; Git's command help is rewritten with this buffer's keys, as Magit's
;; git-rebase-mode-show-keybindings does.
(define %todo-descriptions
  '(("C-c C-c" . "tell Git to make it happen")
    ("C-c C-k" . "tell Git that you changed your mind, i.e., abort")
    ("p" . "move point to previous line")
    ("n" . "move point to next line")
    ("M-p" . "move the commit at point up")
    ("M-n" . "move the commit at point down")
    ("SPC" . "show the commit at point in another buffer")
    ("RET" . "show the commit at point in another buffer and select its window")
    ("C-_" . "undo last change")
    ("d" . "drop the commit at point")
    ("k" . "un-/comment current line")
    ("y" . "insert a line for an arbitrary commit")
    ("z" . "add noop action at point")))

(define %todo-command-keys
  '(("pick" . "c") ("reword" . "r") ("edit" . "m") ("squash" . "s") ("exec" . "x") ("break" . "b") ("drop" . "d")
    ("label" . "l") ("reset" . "t") ("merge" . "M M") ("update-ref" . "u")))

(define %fixup-descriptions
  '(("S" "fixup -c <commit> = use commit, but meld into previous commit," "dropping previous commit's message, and open the editor")
    ("f" "fixup <commit> = use commit, but meld into previous commit," "dropping <commit>'s message")
    ("F" "fixup -C <commit> = use commit, but meld into previous commit," "dropping previous commit's message")))

(define (%pad s n) (string-append s (make-string (fxmax 1 (fx- n (string-length s))) #\space)))

(define (%instructions b)
  (let* ([char (string (%todo-char b))] [count (%line-count b)]
         [start (find (lambda (line) (let ([t (%line-text b line)]) (%starts? t (string-append char " p, pick")))) (iota* 1 count))])
    (when start
      (let loop ([line start] [acc '()] [command #f])
        (let ([t (and (fx<= line count) (%line-text b line))])
          (if (and t (fx> (string-length t) 2) (%starts? t char) (not (string=? (substring t 1 (string-length t)) "")) (char=? (string-ref t 1) #\space)
                   (or (char=? (string-ref t 2) #\space) (and (fx> (string-length t) 3) (char=? (string-ref t 3) #\,))))
              (let* ([body (substring t 2 (string-length t))])
                (if (char=? (string-ref body 0) #\space)
                    (loop (fx+ line 1)
                          (if (member command '("fixup" #f)) acc (cons (string-append char " " (make-string 9 #\space) (let trim ([s body]) (if (and (fx> (string-length s) 0) (char=? (string-ref s 0) #\space)) (trim (substring s 1 (string-length s))) s))) acc))
                          command)
                    (let* ([w (%words (substring body 3 (string-length body)))] [name (if (pair? w) (car w) "")]
                           [key (assoc name %todo-command-keys)])
                      (cond
                        [(string=? name "fixup")
                         (loop (fx+ line 1)
                               (append (reverse (apply append (map (lambda (d) (list (string-append char " " (%pad (car d) 8) " " (cadr d))
                                                                                     (string-append char " " (make-string 9 #\space) (caddr d))))
                                                                   %fixup-descriptions)))
                                       acc)
                               "fixup")]
                        [key (loop (fx+ line 1) (cons (string-append char " " (%pad (cdr key) 8) " " (substring body 3 (string-length body))) acc) name)]
                        [else (loop (fx+ line 1) acc #f)]))))
              (%edit! b
                (lambda ()
                  (buffers:replace! b (%line-start b start) (%line-end b (fx- line 1))
                    (fold-right (lambda (l rest) (if (string=? rest "") l (string-append l "\n" rest))) ""
                                (append (map (lambda (d) (string-append char " " (%pad (car d) 8) " " (cdr d))) %todo-descriptions)
                                        (reverse acc))))))))))))

(define (%todo-setup)
  (let ([b (buffers:current)])
    (%read-todo-char! b)
    (when (todo-instructions?) (%instructions b))
    (%paint-todo! b)
    (buffers:set-modified! b #f)
    (hooks:add-local! with-editor:cancel-checks %confirm-cancel)
    (ask:message "Type C-c C-c to finish, or C-c C-k to cancel")))

;; As git-rebase-cancel-confirm: an edited todo asks before git aborts.
(define (%confirm-cancel b)
  (or (not (buffers:modified? b)) (not (buffers:with-buffer b (confirm-cancel?)))
      (ask:y-or-n? "Abort this rebase? ")))

;;; The status buffer's sections, as Magit's magit-sequence.el and magit-merge.el

(define (%draw-styled node view)
  (haml (:span ([data-face (document:node-attribute node 'face)]) (views:draw-children view node))))

(buffers:define-kind %styled (inline) (draw %draw-styled))

(define (%face face . content) (apply %styled `((face . ,face)) content))

(define (%row action face commit abbrev subject)
  (git-mode:commit-section `((type . commit) (value . ,commit))
    (list (%face face action) " " (%face "git-status.hash" abbrev) " " subject)))

(define (%summary repository commit)
  (or (%line repository (list "log" "-1" "--format=%h%x00%s" commit "--")) ""))

(define (%row-of repository action face commit)
  (let* ([line (%summary repository commit)]
         [zero (let find ([i 0]) (cond [(fx= i (string-length line)) #f] [(char=? (string-ref line i) #\nul) i] [else (find (fx+ i 1))]))])
    (%row action face (or (%rev-parse repository commit) commit)
          (if zero (substring line 0 zero) commit) (if zero (substring line (fx+ zero 1) (string-length line)) ""))))

(define (%patch-id repository revision-arguments)
  (guard (c [(git:failed-condition? c) #f])
    (let ([patch (git:query repository revision-arguments)])
      (and (fx> (bytevector-length patch) 0)
           (let ([w (%words (utf8->string (git:query repository '("patch-id" "--stable") patch)))]) (and (pair? w) (car w)))))))

(define (%commit-patch-id repository commit) (%patch-id repository (list "diff-tree" "-p" "--root" commit)))

;; As Magit's magit-sequence-insert-sequence.
(define (%done-rows repository stop onto orig)
  (let* ([head (%rev-parse repository "HEAD")]
         [onto (or (and onto (%rev-parse repository onto)) head)]
         [done (map (lambda (l) (let ([parts (let split ([s l] [acc '()])
                                                (let ([i (let find ([i 0]) (cond [(fx= i (string-length s)) #f] [(char=? (string-ref s i) #\nul) i] [else (find (fx+ i 1))]))])
                                                  (if i (split (substring s (fx+ i 1) (string-length s)) (cons (substring s 0 i) acc)) (reverse (cons s acc)))))])
                                 parts))
                    (git:output-lines (git:query repository (list "log" "--format=%H%x00%h%x00%s" (string-append onto "..HEAD")))))]
         [stop-full (and stop (%rev-parse repository stop))]
         [stopped-row #f]
         [stop (cond
                 [(not stop-full) #f]
                 [(assoc stop-full done) stop-full]
                 [else
                  (let* ([id (%commit-patch-id repository stop-full)]
                         [matched (and id (find (lambda (d) (equal? id (%commit-patch-id repository (car d)))) done))])
                    (if matched
                        (car matched)
                        (begin
                          (set! stopped-row
                            (cond
                              [(git:unmerged? repository) (%row-of repository "join" "git-sequence.part" stop-full)]
                              [(%modified? repository)
                               (%row-of repository
                                 (cond
                                   [(or (%same-tree? repository (list "diff" "--name-only" "--cached" stop-full "--"))
                                        (%same-tree? repository (list "diff" "--name-only" stop-full "--")))
                                    "goal"]
                                   [(and id (or (equal? id (%patch-id repository '("diff" "--cached" "HEAD")))
                                                (equal? id (%patch-id repository '("diff" "HEAD")))))
                                    "same"]
                                   [else "work"])
                                 "git-sequence.part" stop-full)]
                              [else (%row-of repository "gone" "git-sequence.drop" stop-full)]))
                          #f)))])])
    (append
      (if stopped-row (list stopped-row) '())
      (map (lambda (d)
             (let ([rev (car d)] [abbrev (cadr d)] [subject (if (pair? (cddr d)) (caddr d) "")])
               (cond
                 [(equal? rev stop)
                  (%row (if (and (equal? rev head) orig (equal? (%commit-patch-id repository rev) (%commit-patch-id repository orig))) "stop" "like")
                        (if (equal? rev head) "git-sequence.head" "git-sequence.stop") rev abbrev subject)]
                 [(equal? rev head) (%row "done" "git-sequence.head" rev abbrev subject)]
                 [else (%row "done" "git-sequence.done" rev abbrev subject)])))
           done)
      (list (%row-of repository "onto" (if (equal? onto head) "git-sequence.head" "git-sequence.onto") onto)))))

;; Sections are drawn during a refresh, so they read with queries,
;; which no queued command waits behind.
(define (%same-tree? repository arguments)
  (guard (c [(git:failed-condition? c) #f])
    (null? (git:output-lines (git:query repository arguments)))))

(define (%name-rev repository commit pattern)
  (let ([n (%line repository (list "name-rev" "--name-only" "--no-undefined" (string-append "--refs=" pattern) commit))])
    (and n (not (exists (lambda (c) (memv c '(#\~ #\^))) (string->list n))) n)))

(define (%section type heading rows)
  (list (apply ui:section `((type . ,type) (value . #f)) heading (append rows '("")))))

(define (%merge-section repository status)
  (let ([s (%state repository)])
    (if (and s (eq? (git:sequence-kind s) (git:operation merge)) (pair? (git:sequence-heads s)))
        (let* ([heads (map (lambda (h) (or (%line repository (list "name-rev" "--name-only" "--no-undefined" h)) h)) (git:sequence-heads s))]
               [head (car (git:sequence-heads s))]
               [base (%line repository (list "merge-base" "--octopus" "HEAD" head))]
               [rows (guard (c [(git:failed-condition? c) '()])
                       (git-log:commit-rows repository (list (string-append (or base "HEAD") ".." head)) '("--decorate") '()))])
          (%section 'merging (format "Merging ~a (~a)" (fold-right (lambda (h acc) (if (string=? acc "") h (string-append h ", " acc))) "" heads) (length rows))
                    rows))
        '())))

(define (%rebase-section repository status)
  (let ([s (%state repository)])
    (if (and s (memq (git:sequence-kind s) (list (git:operation rebase) (git:operation rebase-apply))))
        (let* ([head-name (or (git:sequence-head-name s) "HEAD")]
               [name (or (%name-rev repository head-name "refs/heads/*") (if (%starts? head-name "refs/heads/") (substring head-name 11 (string-length head-name)) head-name))]
               [onto (git:sequence-onto s)]
               [onto-name (or (and onto (%name-rev repository onto "refs/heads/*")) (and onto (%short repository onto)) "")]
               [todo (reverse (git:sequence-todo s))]
               [targets (filter values (map (lambda (l) (and (eq? (git:todo-line-kind l) (git:todo-kind commit)) (git:todo-line-target l))) todo))]
               [rows (map (lambda (l)
                            (if (eq? (git:todo-line-kind l) (git:todo-kind commit))
                                (%row (git:todo-line-action l) "git-sequence.pick" (or (%rev-parse repository (git:todo-line-target l)) (git:todo-line-target l))
                                      (or (%short repository (git:todo-line-target l)) (git:todo-line-target l)) (or (git:todo-line-trailer l) ""))
                                (ui:section '((type . step) (value . #f))
                                  (list (%face "git-sequence.pick" (git:todo-line-action l)) (if (git:todo-line-target l) (string-append " " (git:todo-line-target l)) "")))))
                          todo)]
               [done (git:sequence-done s)]
               [orig (and (pair? done) (git:todo-line-target (car (last-pair done))))])
          (%section 'rebase-sequence (string-append "Rebasing " name " onto " onto-name)
                    (append rows (%done-rows repository (git:sequence-stopped s) onto orig))))
        '())))

(define (%patch-number n)
  (let ([s (number->string n)]) (string-append (make-string (fxmax 0 (fx- 4 (string-length s))) #\0) s)))

;; Two git runs however many patches git am has left, as one run per
;; patch made each refresh slow.
(define (%commit-summaries repository revisions)
  (let* ([input (string->utf8 (apply string-append (map (lambda (r) (string-append r "^{commit}\n")) revisions)))]
         [names (map (lambda (line) (let ([w (%words line)]) (and (fx= (length w) 1) (car w))))
                     (git:output-lines (git:query repository '("cat-file" "--batch-check=%(objectname)") input)))]
         [found (filter values names)]
         [summaries (make-hashtable string-hash string=?)])
    (unless (null? found)
      (for-each (lambda (line)
                  (let ([fields (%split-nul line)])
                    (when (fx= (length fields) 3) (hashtable-set! summaries (car fields) fields))))
                (git:output-lines (git:query repository (append '("log" "--no-walk=unsorted" "--format=%H%x00%h%x00%s") found)))))
    (map (lambda (revision name) (cons revision (and name (hashtable-ref summaries name #f)))) revisions names)))

(define (%split-nul s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) #\nul) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(ui:define-section-kind patch-section)

(commands:define-command (visit-patch)
  "Visits the patch file of the row at point in Applying patches."
  (let ([path (git-mode:value-at-point '(patch))])
    (unless path
      (error 'git-sequence:visit-patch "There is no thing at point that could be visited"))
    (layout:switch-to-buffer (files:visit path))))

;; As Magit's magit-insert-am-sequence.
(define (%am-section repository status)
  (let ([s (%state repository)])
    (if (and s (eq? (git:sequence-kind s) (git:operation am)))
        (let* ([first (+ (length (git:sequence-done s)) 1)]
               [todo (git:sequence-todo s)]
               [summaries (%commit-summaries repository (filter values (map git:todo-line-target todo)))]
               [rows (let loop ([todo todo] [n first] [acc '()])
                       (if (null? todo)
                           acc
                           (let* ([l (car todo)] [stop? (= n first)]
                                  [action (if stop? "stop" "pick")] [face (if stop? "git-sequence.stop" "git-sequence.pick")]
                                  [summary (let ([target (git:todo-line-target l)]) (and target (cdr (assoc target summaries))))])
                             (loop (cdr todo) (+ n 1)
                                   (cons (if summary
                                             (%row action face (car summary) (cadr summary) (caddr summary))
                                             (patch-section `((type . patch)
                                                              (value . ,(string-append (git:repository-git-folder repository) "rebase-apply/" (%patch-number n))))
                                               (list (%face face action) " " (%face "git-status.hash" (%patch-number n)) " "
                                                     (or (git:todo-line-trailer l) ""))))
                                         acc)))))])
          (%section 'rebase-sequence "Applying patches" (append rows (%done-rows repository #f "ORIG_HEAD" #f))))
        '())))

(define (%sequencer-section repository status)
  (let ([s (%state repository)])
    (if (and s (memq (git:sequence-kind s) (list (git:operation cherry-pick) (git:operation revert))))
        (let* ([todo (git:sequence-todo s)]
               [rest (reverse (if (pair? todo) (cdr todo) '()))]
               [rows (map (lambda (l) (%row (git:todo-line-action l) "git-sequence.pick" (or (%rev-parse repository (git:todo-line-target l)) (git:todo-line-target l))
                                            (git:todo-line-target l) (or (git:todo-line-trailer l) "")))
                          (filter (lambda (l) (member (git:todo-line-action l) '("pick" "revert"))) rest))])
          (%section 'sequence (if (eq? (git:sequence-kind s) (git:operation cherry-pick)) "Cherry Picking" "Reverting")
                    (append rows (%done-rows repository (git:sequence-stopped s) (git:sequence-onto s) #f))))
        '())))

;; As Magit's magit-sequencer-process-sentinel: once a rebase, am, cherry-pick
;; or revert command ends and the status buffer shows the new state, point
;; goes to HEAD's row in its section. git:command-ended runs before the
;; refresh, whose task git-mode spawns from its own entry, so the end is
;; noted there and acted on after the refresh.
(define %ended (make-hashtable string-hash string=?))

(define (%sequence-command? arguments)
  (let ([arguments (let skip ([a arguments]) (if (and (pair? a) (equal? (car a) "-c") (pair? (cdr a))) (skip (cddr a)) a))])
    (and (pair? arguments) (member (car arguments) '("rebase" "am" "cherry-pick" "revert"))
         (not (member "--abort" arguments)))))

(define (%command-ended repository command)
  (when (%sequence-command? (git:command-arguments command))
    (hashtable-set! %ended (git:repository-root repository) #t)))

(define (%after-refresh repository)
  (when (hashtable-ref %ended (git:repository-root repository) #f)
    (hashtable-delete! %ended (git:repository-root repository))
    (let ([head (%rev-parse repository "HEAD")])
      (for-each
        (lambda (b)
          (when (equal? (git:repository-root (buffers:with-buffer b (git-mode:repository))) (git:repository-root repository))
            (let ([s (or (ui:find-section b (list (cons 'commit head) (cons 'rebase-sequence #f)))
                         (ui:find-section b (list (cons 'commit head) (cons 'sequence #f))))])
              (when s
                (for-each (lambda (v) (views:set-point! v (ui:section-heading-start s))) (views:showing b))))))
        (filter git-status:buffer? (buffers:all))))))

;;; In the commit menu: fixups rebased into place at once

(define (%instant! option commit arguments)
  (git-commit:fixup-then-rebase option commit arguments
    (lambda (repository target)
      (git-commit:check-published! repository target (git-mode:confirmation amend-published))
      (%interactive! repository target '("--autosquash" "--autostash" "--keep-empty") "" "true" #f #t #f #f))))

(commands:define-command (commit-instant-fixup [commit (%commit-at-point)] [arguments (transient:arguments git-commit:menu)])
  "Makes a fixup commit for COMMIT, picked in a log, and rebases it into place at once."
  (%instant! "--fixup=" commit arguments))

(commands:define-command (commit-instant-squash [commit (%commit-at-point)] [arguments (transient:arguments git-commit:menu)])
  "Makes a squash commit for COMMIT, picked in a log, and rebases it into place at once."
  (%instant! "--squash=" commit arguments))

;;; Menus and keys

(define (%in-progress? predicate) (let ([r (%scope-repository)]) (and r (predicate r))))

(define (%rebase-merges-reader question)
  (ask:multiple-choice "Rebase merges: " (list (ask:option "n" "no-rebase-cousins" "no-rebase-cousins") (ask:option "r" "rebase-cousins" "rebase-cousins"))))

(define (%scope-description field unset)
  (let* ([s (transient:scope)] [v (and (%menu-scope? s) (field s))])
    (cond [(not v) "…"] [(eq? v 'none) unset] [else v])))

(define (%upstream-description) (%scope-description %menu-scope-upstream "@{upstream}, setting that"))

(define (%push-description) (%scope-description %menu-scope-push-branch "pushRemote, setting that"))

(define (%sequencer-actions continue-key)
  (list (transient:command continue-key "Continue" sequencer-continue) (transient:command "s" "Skip" sequencer-skip)
        (transient:command "a" "Abort" sequencer-abort)))

(apply transient:add! merge-menu "Arguments"
  (map (lambda (e) (transient:shown-if (lambda () (not (%in-progress? %merging?))) e))
       (list (transient:switch "- f" "Fast-forward only" "--ff-only")
              (transient:switch "- n" "No fast-forward" "--no-ff")
              (transient:valued-switch "- s" "Strategy" "--strategy=" (%option-reader "Strategy" '("resolve" "recursive" "octopus" "ours" "subtree")))
              (transient:at-level 5 (transient:valued-switch "- X" "Strategy Option" "--strategy-option=" (%option-reader "Strategy Option" '("ours" "theirs" "patience"))))
              (transient:at-level 5 (transient:switch "- b" "Ignore changes in amount of whitespace" "-Xignore-space-change"))
              (transient:at-level 5 (transient:switch "- w" "Ignore whitespace when comparing lines" "-Xignore-all-space"))
              (transient:at-level 5 (transient:valued-switch "- A" "Diff algorithm" "-Xdiff-algorithm=" (%option-reader "Diff algorithm" '("default" "minimal" "patience" "histogram"))))
              (%gpg-sign)
              (%signoff))))
(transient:add-computed! merge-menu "Actions"
  (lambda ()
    (if (%in-progress? %merging?)
        (list (transient:command "m" "Commit merge" git-commit:create) (transient:command "a" "Abort merge" merge-abort))
        (list (transient:command "m" "Merge" merge) (transient:command "e" "Merge and edit message" merge-edit-message)
              (transient:command "n" "Merge but don't commit" merge-no-commit) (transient:command "a" "Absorb" absorb)
              (transient:command "p" "Preview merge" merge-preview) (transient:command "s" "Squash merge" merge-squash)
              (transient:command "d" "Dissolve" dissolve)))))
(apply transient:add! rebase-menu "Arguments"
  (map (lambda (e) (transient:shown-if (lambda () (not (%in-progress? %rebasing?))) e))
       (list (transient:switch "- k" "Keep empty commits" "--keep-empty")
              (transient:valued-switch "- r" "Rebase merges" "--rebase-merges=" %rebase-merges-reader)
              (transient:switch "- u" "Update branches" "--update-refs")
              (transient:at-level 7 (transient:valued-switch "- s" "Strategy" "--strategy=" (%option-reader "Strategy" '("resolve" "recursive" "octopus" "ours" "subtree"))))
              (transient:at-level 7 (transient:valued-switch "- X" "Strategy Option" "--strategy-option=" (%option-reader "Strategy Option" '("ours" "theirs" "patience"))))
              (transient:at-level 7 (transient:valued-switch "= X" "Diff algorithm" "-Xdiff-algorithm=" (%option-reader "Diff algorithm" '("default" "minimal" "patience" "histogram"))))
              (transient:at-level 7 (transient:switch "- f" "Force rebase" "--force-rebase"))
              (transient:switch "- d" "Use author date as committer date" "--committer-date-is-author-date")
              (transient:switch "- t" "Use current time as author date" "--ignore-date")
              (transient:switch "- a" "Autosquash" "--autosquash")
              (transient:switch "- A" "Autostash" "--autostash")
              (transient:switch "- i" "Interactive" "--interactive")
              (transient:switch "- h" "Disable hooks" "--no-verify")
              (transient:at-level 7 (transient:valued-switch "- x" "Run command after commits" "--exec=" (lambda (q) (ask:line "Run command after commits: "))))
              (%gpg-sign)
              (%signoff))))
(transient:add-computed! rebase-menu (lambda () (let ([r (%scope-repository)]) (string-append "Rebase " (or (and r (%current-branch r)) "HEAD") " onto")))
  (lambda ()
    (let ([r (%scope-repository)])
      (cond
        [(and r (%rebasing? r)) '()]
        [(and r (%current-branch r))
         (list (transient:command "p" %push-description rebase-onto-push-branch) (transient:command "u" %upstream-description rebase-onto-upstream)
               (transient:command "e" "elsewhere" rebase-elsewhere))]
        [else (list (transient:command "e" "elsewhere" rebase-elsewhere))]))))
(transient:add-computed! rebase-menu "Rebase"
  (lambda ()
    (if (%in-progress? %rebasing?)
        '()
        (list (transient:command "i" "interactively" rebase-interactive) (transient:command "s" "a subset" rebase-subset)
              (transient:command "m" "to modify a commit" rebase-edit-commit) (transient:command "w" "to reword a commit" rebase-reword-commit)
              (transient:command "k" "to remove a commit" rebase-remove-commit) (transient:command "f" "to autosquash" rebase-autosquash)))))
(transient:add-computed! rebase-menu "Actions"
  (lambda ()
    (if (%in-progress? %rebasing?)
        (list (transient:command "r" "Continue" rebase-continue) (transient:command "s" "Skip" rebase-skip)
              (transient:command "e" "Edit" rebase-edit) (transient:command "a" "Abort" rebase-abort))
        '())))
(apply transient:add! cherry-pick-menu "Arguments"
  (map (lambda (e) (transient:shown-if (lambda () (not (%in-progress? %sequencing?))) e))
       (list (transient:valued-switch "- m" "Replay merge relative to parent" "--mainline=" (lambda (q) (number->string (ask:number "Replay merge relative to parent: "))))
              (transient:valued-switch "= s" "Strategy" "--strategy=" (%option-reader "Strategy" '("resolve" "recursive" "octopus" "ours" "subtree")))
              (transient:switch "- F" "Attempt fast-forward" "--ff")
              (transient:switch "- x" "Reference cherry in commit message" "-x")
              (transient:switch "- e" "Edit commit messages" "--edit")
              (%gpg-sign)
              (%signoff))))
(transient:add-computed! cherry-pick-menu "Apply here"
  (lambda ()
    (if (%in-progress? %sequencing?)
        '()
        (list (transient:command "A" "Pick" cherry-pick) (transient:command "a" "Apply" cherry-apply)
              (transient:command "h" "Harvest" cherry-harvest) (transient:command "m" "Squash" merge-squash)))))
(transient:add-computed! cherry-pick-menu "Apply elsewhere"
  (lambda ()
    (if (%in-progress? %sequencing?)
        '()
        (list (transient:command "d" "Donate" cherry-donate) (transient:command "n" "Spinout" cherry-spinout)
              (transient:command "s" "Spinoff" cherry-spinoff)))))
(transient:add-computed! cherry-pick-menu "Actions"
  (lambda () (if (%in-progress? %sequencing?) (%sequencer-actions "A") '())))
(apply transient:add! revert-menu "Arguments"
  (map (lambda (e) (transient:shown-if (lambda () (not (%in-progress? %sequencing?))) e))
       (list (transient:valued-switch "- m" "Replay merge relative to parent" "--mainline=" (lambda (q) (number->string (ask:number "Replay merge relative to parent: "))))
              (transient:switch "- e" "Edit commit message" "--edit")
              (transient:switch "- E" "Don't edit commit message" "--no-edit")
              (transient:valued-switch "= s" "Strategy" "--strategy=" (%option-reader "Strategy" '("resolve" "recursive" "octopus" "ours" "subtree")))
              (%gpg-sign)
              (%signoff))))
(transient:add-computed! revert-menu "Actions"
  (lambda ()
    (if (%in-progress? %sequencing?)
        (%sequencer-actions "V")
        (list (transient:command "V" "Revert commit(s)" revert) (transient:command "v" "Revert changes" revert-no-commit)))))
(transient:add! reset-menu "Reset"
  (transient:command "b" "branch" git-branches:reset)
  (transient:command "f" "file" git-file:checkout))
(transient:add! reset-menu "Reset this"
  (transient:command "m" "mixed    (HEAD and index)" reset-mixed)
  (transient:command "s" "soft     (HEAD only)" reset-soft)
  (transient:command "h" "hard     (HEAD, index and worktree)" reset-hard)
  (transient:command "k" "keep     (HEAD and index, keeping uncommitted)" reset-keep)
  (transient:command "i" "index    (only)" reset-index)
  (transient:command "w" "worktree (only)" reset-worktree))
(transient:add! reset-menu "Undo"
  (transient:command "u" "Undo" undo)
  (transient:command "U" "Redo" redo))
(transient:add! git-commit:menu "Edit and rebase"
  (transient:command "F" "Instant fixup" commit-instant-fixup)
  (transient:command "S" "Instant squash" commit-instant-squash))
(transient:add! git-mode:dispatch-menu #f
  (transient:command "A" "Apply" show-cherry-pick-menu)
  (transient:command "m" "Merge" show-merge-menu)
  (transient:command "r" "Rebase" show-rebase-menu)
  (transient:command "V" "Revert" show-revert-menu)
  (transient:command "X" "Reset" show-reset-menu))
(keys:bind! git-mode:keymap "m" show-merge-menu)
(keys:bind! git-mode:keymap "r" show-rebase-menu)
(keys:bind! git-mode:keymap "A" show-cherry-pick-menu)
(keys:bind! git-mode:keymap "a" cherry-apply)
(keys:bind! git-mode:keymap "V" show-revert-menu)
(keys:bind! git-mode:keymap "v" revert-no-commit)
(keys:bind! git-mode:keymap "x" reset-quickly)
(keys:bind! git-mode:keymap "X" show-reset-menu)
(for-each (lambda (k) (keys:bind! todo-keymap (car k) (cdr k)))
  (list (cons "c" todo-pick) (cons "d" todo-drop) (cons "r" todo-reword) (cons "w" todo-reword) (cons "e" todo-edit) (cons "m" todo-edit)
        (cons "s" todo-squash) (cons "S" todo-squish) (cons "f" todo-fixup) (cons "F" todo-alter) (cons "A" todo-alter)
        (cons "k" todo-kill-line) (cons "C-k" todo-kill-line)
        (cons "M-p" todo-move-line-up) (cons "M-<up>" todo-move-line-up) (cons "C-x C-t" todo-move-line-up)
        (cons "M-n" todo-move-line-down) (cons "M-<down>" todo-move-line-down)
        (cons "x" todo-exec) (cons "l" todo-label) (cons "t" todo-reset) (cons "u" todo-update-ref) (cons "M M" todo-merge)
        (cons "M t" todo-merge-toggle-editmsg) (cons "b" todo-break) (cons "z" todo-noop) (cons "y" todo-insert)
        (cons "RET" todo-show-commit) (cons "SPC" todo-show-or-scroll-up) (cons "DEL" todo-show-or-scroll-down)
        (cons "p" editing:previous-line) (cons "n" editing:next-line) (cons "q" keys:undefined)
        (cons "C-/" todo-undo) (cons "C-_" todo-undo) (cons "C-x u" todo-undo)))
(hooks:add! todo-mode-hook %todo-setup)
(hooks:add! auto-mode:choosers %choose-todo-mode -20)
(hooks:add! git-status:sections %merge-section -40)
(hooks:add! git-status:sections %rebase-section -30)
(hooks:add! git-status:sections %am-section -20)
(keys:remap! patch-section-keys git-mode:visit-thing visit-patch)
(hooks:add! git-status:sections %sequencer-section -10)
(hooks:add! git:command-ended %command-ended)
(hooks:add! git-mode:after-refresh %after-refresh)
(tables:set! web:stylesheets 'git-sequence "git-sequence/git-sequence.css")

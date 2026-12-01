#!tuna
(import (git-mode) (git) (git-branches) (git-diff) (diff) (diff-sections) (transient) (ask) (status-line) (ui) (buffers) (document) (views)
        (layout) (keys) (commands) (modes) (hooks) (options) (tables))

(define %self (current-owner))

(options:define-option %stash-of #f (lambda (v) (or (not v) (string? v))) "A stash buffer's stash, set locally.")

(hooks:define-hook sections "Procedures of the repository and the stash, each returning a list of section datums of the stash buffer.")

(tables:define-table keymap "Keys in stash buffers.")

(hooks:define-hook mode-hook "Called in each stash buffer as its mode is set.")

(modes:define-major-mode mode
  (parent git-diff:mode)
  (lighter "Git Stash")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(tables:define-table list-keymap "Keys in the stash list.")

(hooks:define-hook list-mode-hook "Called in each stash list as its mode is set.")

(modes:define-major-mode list-mode
  (parent git-mode:mode)
  (lighter "Git Stashes")
  (keymap list-keymap)
  (hook list-mode-hook)
  (plugin-only #t))

(transient:define-menu menu "Stashing changes and using stashes." (title "Stash"))


(define (%stash-at-point)
  (let ([b (buffers:current)])
    (or (git-mode:value-at-point '(stash))
        (and b (eq? (modes:major-mode b) mode) (buffers:with-buffer b (%stash-of))))))

(define (%summary repository)
  (string-append (or (git:status-branch (git:status repository)) "(no branch)") ": "
                 (let ([out (utf8->string (git:query repository '("log" "-1" "--format=%h %s")))])
                   (substring out 0 (fxmax 0 (fx- (string-length out) 1))))))

(define (read-message)
  (let* ([default (string-append "On " (%summary (git-mode:current-repository)))]
         [answer (ask:line "Stash message (default: On…:…): " default)])
    (if (string=? answer "") default answer)))

(define (%stash-choices repository)
  (map (lambda (s) (cons (string-append (git:stash-name s) " " (git:stash-subject s)) (git:stash-name s))) (git:stashes repository)))

(define (%read-stash prompt)
  (let* ([repository (git-mode:current-repository)] [choices (%stash-choices repository)] [at (%stash-at-point)])
    (when (null? choices)
      (error 'git-stash "No stash found"))
    (let ([default (or at (cdar choices))])
      (ask:choice (git-mode:question prompt default)
                  (let ([first (find (lambda (c) (equal? (cdr c) default)) choices)])
                    (if first (cons first (remq first choices)) choices))))))

(define (%stash-or-read prompt) (or (%stash-at-point) (%read-stash prompt)))

(define (%subject repository stash)
  (let ([s (find (lambda (s) (string=? (git:stash-name s) stash)) (git:stashes repository))])
    (if s (git:stash-subject s) "")))

(define (%including arguments prefix)
  (cond
    [(or (member "--all" arguments) (and (pair? prefix) (>= (car prefix) 16))) (git:stash-including ignored)]
    [(or (member "--include-untracked" arguments) prefix) (git:stash-including untracked)]
    [else (git:stash-including tracked)]))

;; A step tried before another is a failure its caller handles.
(define (%try repository arguments input)
  (let-values ([(exit output) (git-mode:try repository arguments input)])
    (eqv? exit 0)))

;; As Magit's magit--run-git-stash: git stash exits 1 both when it
;; installed a conflict, which ends the apply, and when it could not,
;; which it says first with "error: ".
(define (%stash-step repository arguments)
  (let-values ([(exit output) (git-mode:try repository (cons "stash" arguments))])
    (or (eqv? exit 0)
        (and (eqv? exit 1)
             (not (and (fx>= (string-length output) 7) (string=? "error: " (substring output 0 7))))))))

(define (%in-sequence repository thunk) (git-mode:call-with-failures-reported repository thunk))

(define (%unmerged? repository)
  (exists (lambda (e) (eq? (git:entry-index e) 'unmerged)) (git:status-entries (git:status repository))))

(define (%save! who message part including reset none)
  (let ([repository (git-mode:current-repository)])
    (%in-sequence repository
      (lambda ()
        (let ([commit (git:stash-create repository message part including)])
          (unless commit
            (error who none))
          (git:stash-store repository commit message)
          (when reset
            (reset repository)
            (unless (eq? including 'tracked)
              (git:run repository (append '("clean" "--force" "-d") (if (eq? including 'ignored) '("-x") '()))))))))))

(define (%reset-hard repository) (git:run repository '("reset" "--hard" "HEAD" "--")))

(define (%reset-worktree repository) (git:run repository '("checkout" "--" ".")))

(define (%read-stash-message)
  (when (and (%unmerged? (git-mode:current-repository))
             (not (ask:y-or-n? "Stashing and resetting during a merge conflict.  Applying the resulting stash won't restore the merge state.  Proceed anyway? ")))
    (error 'git-stash:stash "Abort"))
  (read-message))

(commands:define-command (stash [message (%read-stash-message)] [untracked (commands:prefix-argument)] [arguments (transient:arguments menu)])
  "Stashes the index and the working tree under MESSAGE, then resets both to HEAD."
  (%save! 'git-stash:stash message (git:stash-part both) (%including arguments untracked) %reset-hard "No local changes to save"))

(define (%apply-patch repository patch arguments) (git:run repository (append '("apply" "-p1" "--whitespace=nowarn") arguments '("-")) patch))

;; The index comes out as Magit takes it, a reverse apply to the index and
;; then to the working tree, but with no whitespace option, which would
;; undo staged renames; both are checked first, so no stash is stored
;; that could not be taken out.
(commands:define-command (stash-index [message (read-message)])
  "Stashes the staged changes and takes them out of the index and the working tree, keeping the unstaged ones."
  (let* ([repository (git-mode:current-repository)]
         [patch (git:query repository '("diff" "--cached" "--no-ext-diff" "--no-textconv" "--binary"))])
    (when (fx= (bytevector-length patch) 0)
      (error 'git-stash:stash-index "No staged changes to save"))
    (unless (and (%try repository '("apply" "-p1" "--whitespace=nowarn" "--reverse" "--cached" "--check" "-") patch)
                 (%try repository '("apply" "-p1" "--whitespace=nowarn" "--reverse" "--check" "-") patch))
      (error 'git-stash:stash-index "Cannot stash the index alone: unstaged changes overlap it"))
    (%save! 'git-stash:stash-index message (git:stash-part index) (git:stash-including tracked)
            (lambda (repository)
              (%apply-patch repository patch '("--reverse" "--cached"))
              (%apply-patch repository patch '("--reverse")))
            "No staged changes to save")))

(commands:define-command (stash-worktree [message (read-message)] [untracked (commands:prefix-argument)] [arguments (transient:arguments menu)])
  "Stashes the unstaged changes and resets the working tree to the index, which stays."
  (%save! 'git-stash:stash-worktree message (git:stash-part worktree) (%including arguments untracked) %reset-worktree "No unstaged changes to save"))

(commands:define-command (stash-keeping-index [message (read-message)] [untracked (commands:prefix-argument)] [arguments (transient:arguments menu)])
  "Stashes the index and the working tree, then resets the working tree to the index."
  (%save! 'git-stash:stash-keeping-index message (git:stash-part both) (%including arguments untracked) %reset-worktree "No local changes to save"))

(define (snapshot part including)
  (unless (memq part '(both index worktree))
    (assertion-violation 'git-stash:snapshot "not a git:stash-part" part))
  (unless (memq including '(tracked untracked ignored))
    (assertion-violation 'git-stash:snapshot "not a git:stash-including" including))
  (let ([repository (git-mode:current-repository)])
    (%save! 'git-stash:snapshot (string-append "WIP on " (%summary repository)) part including #f
            (case part [(index) "No staged changes to save"] [(worktree) "No unstaged changes to save"] [else "No local changes to save"]))))

(commands:define-command (snapshot-both [untracked (commands:prefix-argument)] [arguments (transient:arguments menu)])
  "Stores a stash of the index and the working tree, changing no file."
  (snapshot (git:stash-part both) (%including arguments untracked)))

(commands:define-command (snapshot-index)
  "Stores a stash of the index, changing no file."
  (snapshot (git:stash-part index) (git:stash-including tracked)))

(commands:define-command (snapshot-worktree [untracked (commands:prefix-argument)] [arguments (transient:arguments menu)])
  "Stores a stash of the unstaged changes, changing no file."
  (snapshot (git:stash-part worktree) (%including arguments untracked)))

(define (%nul-separated bytes)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (bytevector-length bytes)) (reverse acc)]
      [(fx= (bytevector-u8-ref bytes i) 0)
       (loop (fx+ i 1) (fx+ i 1) (cons (utf8->string (let ([b (make-bytevector (fx- i start))]) (bytevector-copy! bytes start b 0 (fx- i start)) b)) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%apply! repository action stash)
  (unless (or (%stash-step repository (list action "--index" stash))
              (%stash-step repository (list "apply" stash)))
    (let* ([range (string-append stash "^.." stash)]
           [stashed (%nul-separated (git:query repository (list "diff" "-z" "--name-only" range "--")))]
           [conflicts (list-sort string<?
                        (filter (lambda (f) (member f stashed))
                                (append (map git:entry-path (filter (lambda (e) (not (eq? (git:entry-worktree e) 'unmodified)))
                                                                    (git:status-entries (git:status repository))))
                                        (map utf8->string (git:untracked repository (git:untracked-listing all))))))]
           [how (if (or (null? conflicts) (memq (git-mode:confirmation stash-apply-3way) (git-mode:no-confirm)))
                    "--3way"
                    (ask:multiple-choice
                      (string-append "Could not apply stash because of unstaged changes.\n\n"
                                     "To do a tree-way merge, these files have to be staged\n"
                                     (fold-left (lambda (acc f) (string-append acc "  " f "\n")) "" conflicts) "\n")
                      (list (ask:option "s" (string-append "stage file" (if (pair? (cdr conflicts)) "s" "") " and apply with \"git apply --3way\"") "--3way")
                            (ask:option "r" "apply with \"git apply --reject\"" "--reject")
                            (ask:option "c" "cancel" #f))))])
      (when how
        (when (and (string=? how "--3way") (pair? conflicts))
          (git:stage repository conflicts))
        (%apply-patch repository (git:query repository (list "diff" "--no-ext-diff" "--no-textconv" "--binary" range)) (list how))))))

(commands:define-command (apply-stash [stash (%stash-or-read "Apply stash")])
  "Applies STASH, the one at point with no question; the stash stays."
  (let ([repository (git-mode:current-repository)])
    (%in-sequence repository (lambda () (%apply! repository "apply" stash)))))

(define (%drop! repository stash)
  (let ([short (car (git:output-lines (git:query repository (list "rev-parse" "--short" stash))))])
    (git:run repository (list "stash" "drop" stash))
    (ask:message (string-append "Deleted refs/" stash " (was " short ")"))))

;; As Magit's magit-dwim-selection: a stash chosen from the list has been
;; confirmed by choosing it.
(define (%confirmed-or-read action prompt)
  (let ([at (%stash-at-point)])
    (if at
        (begin
          (git-mode:confirm action (string-append prompt " " at " " (%subject (git-mode:current-repository) at) "? "))
          at)
        (%read-stash prompt))))

(commands:define-command (pop [stash (%confirmed-or-read (git-mode:confirmation pop-stash) "Pop stash")])
  "Pops STASH with its index, which git drops unless it conflicts; else applies it as git-stash:apply-stash does, keeping it."
  (let ([repository (git-mode:current-repository)])
    (%in-sequence repository (lambda () (%apply! repository "pop" stash)))))

(define (%read-drop)
  (let ([selected (git-mode:region-values 'stash)])
    (if (fx> (length selected) 1)
        (begin
          (git-mode:confirm (git-mode:confirmation drop-stashes)
                            (git-mode:question-with-items selected (format "Drop ~a stashes? " (length selected))))
          selected)
        (list (%confirmed-or-read (git-mode:confirmation drop-stash) "Drop stash")))))

(define (%stash-index stash)
  (string->number (substring stash 7 (fx- (string-length stash) 1))))

(commands:define-command (drop [stashes (%read-drop)])
  "Drops STASHES, the oldest first."
  (let ([repository (git-mode:current-repository)])
    (%in-sequence repository
      (lambda ()
        (for-each (lambda (s) (%drop! repository s))
                  (list-sort (lambda (a b) (> (%stash-index a) (%stash-index b))) stashes))))))

(commands:define-command (clear)
  "Asks, then drops every stash."
  (let ([repository (git-mode:current-repository)])
    (git-mode:confirm (git-mode:confirmation drop-stashes) "Drop all stashes in refs/stash? ")
    (%in-sequence repository (lambda () (git:run repository '("update-ref" "-d" "refs/stash"))))))

(define (%read-branch)
  (let ([stash (%stash-or-read "Branch stash")])
    (list stash (ask:line "Branch name: "))))

(commands:define-command (branch [stash+name (%read-branch)])
  "Makes a branch NAME at the stash's commit, checks it out and applies the stash, with git stash branch."
  (git-mode:start (git-mode:current-repository) (list "stash" "branch" (cadr stash+name) (car stash+name)) (lambda (command) (void)))
  (void))

(commands:define-command (branch-here [stash+name (%read-branch)])
  "Makes a branch NAME at the current branch, checks it out, and applies the stash."
  (let* ([repository (git-mode:current-repository)] [current (or (git:status-branch (git:status repository)) "HEAD")])
    (%in-sequence repository
      (lambda ()
        (git:run repository (list "checkout" "-b" (cadr stash+name) current))
        (git-branches:choose-upstream! repository (cadr stash+name) current)
        (%apply! repository "apply" (car stash+name))))))

(define (%files-section repository type title files revision)
  (if (null? files)
      '()
      (list (apply ui:section `((type . ,type) (value . ,revision)) title
                   (append (map (lambda (f) (diff-sections:file-section f `((revision . ,revision)) git-mode:file-section)) files)
                           '(""))))))

(define (worktree-section repository stash)
  (%files-section repository 'stash-worktree "Unstaged"
                  (git:diff repository (append (git:diff-arguments) (list (string-append stash "^2") stash))) stash))

(define (index-section repository stash)
  (%files-section repository 'stash-index "Staged"
                  (git:diff repository (append (git:diff-arguments) (list (string-append stash "^") (string-append stash "^2"))))
                  (string-append stash "^2")))

(define (untracked-section repository stash)
  (if (guard (c [(git:failed-condition? c) #f]) (git:query repository (list "rev-parse" "--verify" "-q" (string-append stash "^3"))))
      (%files-section repository 'stash-untracked "Untracked files"
                      (git:show repository (string-append stash "^3") (git:diff-arguments)) (string-append stash "^3"))
      '()))

(define (%refresh-stash! b)
  (buffers:with-buffer b
    (let ([repository (git-mode:repository)] [stash (%stash-of)])
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (apply append (map (lambda (entry) (entry repository stash)) (hooks:entries sections))))))
  (diff-sections:refine! b))

(define (%side-in-stash section view) (and (memq (ui:section-type section) '(file hunk)) 'committed))

(define (%stash-source b)
  (lambda (container external files)
    (let-values ([(repository stash) (buffers:with-buffer b (values (git-mode:repository) (%stash-of)))])
      (let ([arguments (buffers:with-buffer b (git:diff-arguments))])
        (case (ui:section-type container)
          [(stash-index) (git:diff-with repository (append arguments (list (string-append stash "^") (string-append stash "^2"))) external files)]
          [(stash-untracked) (git:show-with repository (string-append stash "^3") arguments external files)]
          [else (git:diff-with repository (append arguments (list (string-append stash "^2") stash)) external files)])))))

(define (%stash-buffer repository stash)
  (let ([b (git-mode:buffer repository "git-stash" mode %refresh-stash!)])
    (buffers:with-buffer b
      (call-as-owner %self
        (lambda () (options:set-local! %stash-of stash git-mode:side %side-in-stash diff-sections:source (%stash-source b)))))
    (git-mode:refresh-buffer b)
    b))

(define (%read-shown)
  (if (commands:prefix-argument) (%read-stash "Show stash") (%stash-or-read "Show stash")))

(commands:define-command (show [stash (%read-shown)])
  "Shows the stash buffer of STASH, the one at point unless C-u, in another view, and selects it."
  (layout:select! (layout:display-buffer (%stash-buffer (git-mode:current-repository) stash))))

(define (%show-or-scroll! scroll)
  (let* ([repository (git-mode:current-repository)] [stash (%stash-or-read "Show stash")]
         [existing (let ([b (git-mode:unlocked-buffer repository mode)])
                     (and b (pair? (views:showing b)) (equal? stash (buffers:with-buffer b (%stash-of))) b))])
    (if existing
        (let ([v (car (views:showing existing))])
          (guard (c [(views:scroll-limit? c) (views:set-point! v 0)])
            (scroll v)))
        (layout:display-buffer (%stash-buffer repository stash)))))

(commands:define-command (show-or-scroll-up)
  "Shows the stash at point without selecting it; when its buffer already shows it, scrolls it up a page."
  (%show-or-scroll! views:scroll-forward!))

(commands:define-command (show-or-scroll-down)
  "As git-stash:show-or-scroll-up, scrolling down."
  (%show-or-scroll! views:scroll-backward!))

(define (%show-description view)
  (let* ([b (views:buffer view)] [stash (and b (eq? (modes:major-mode b) mode) (buffers:with-buffer b (%stash-of)))])
    (and stash
         (let ([subject (%subject (buffers:with-buffer b (git-mode:repository)) stash)])
           (string-append "S" (substring stash 1 (string-length stash)) " " subject)))))

(status-line:define-segment heading (show %show-description))

(define (%refresh-list! b)
  (buffers:with-buffer b
    (let ([stashes (git:stashes (git-mode:repository))])
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (list (apply git-mode:stashes-section '((type . stashes) (value . "refs/stash") (hidden . #f)) "Stashes"
                     (map (lambda (s) (git-mode:stash-section `((type . stash) (value . ,(git:stash-name s)))
                                     (list (git-mode:margin (git:stash-name s) (git:stash-time s) "") (git:stash-name s) " " (git:stash-subject s))))
                          stashes)))))))

(commands:define-command (show-list)
  "Shows the list of stashes, in the view of the Git buffer it is called from."
  (let ([b (git-mode:buffer (git-mode:current-repository) "git-stashes" list-mode %refresh-list!)])
    (git-mode:refresh-buffer b)
    (git-mode:show-buffer! b)))

(define (%stash-diff section view) (commands:run show (ui:section-value section)) #t)

(define (%stashes-diff section view) (commands:run show-list) #t)

(commands:define-command (show-menu)
  "Shows the stash menu."
  (git-mode:current-repository)
  (transient:show! menu))

(transient:add! menu "Arguments"
  (transient:switch "- u" "Also save untracked files" "--include-untracked")
  (transient:switch "- a" "Also save untracked and ignored files" "--all"))
(transient:add! menu "Stash"
  (transient:command "z" "both" stash)
  (transient:command "i" "index" stash-index)
  (transient:command "w" "worktree" stash-worktree)
  (transient:command "x" "keeping index" stash-keeping-index))
(transient:add! menu "Snapshot"
  (transient:command "Z" "both" snapshot-both)
  (transient:command "I" "index" snapshot-index)
  (transient:command "W" "worktree" snapshot-worktree))
(transient:add! menu "Use"
  (transient:command "a" "Apply" apply-stash)
  (transient:command "p" "Pop" pop)
  (transient:command "k" "Drop" drop))
(transient:add! menu "Inspect"
  (transient:command "l" "List" show-list)
  (transient:command "v" "Show" show))
(transient:add! menu "Transform"
  (transient:command "b" "Branch" branch)
  (transient:command "B" "Branch here" branch-here))
(transient:add! git-mode:dispatch-menu #f (transient:command "z" "Stash" show-menu))
(transient:add! git-diff:menu "Actions" (transient:command "t" "Show stash" show))
(keys:bind! git-mode:keymap "z" show-menu)
(keys:bind! list-keymap "L" git-mode:show-margin-menu)
(tables:set! git-mode:margins list-mode (git-mode:margin-settings (git-mode:margin-parts shown) (git-mode:margin-style age) 18))
(keys:remap! git-mode:stash-section-keys git-mode:visit-thing show)
(keys:remap! git-mode:stash-section-keys git-mode:delete-thing drop)
(keys:bind! git-mode:stash-section-keys "a" apply-stash)
(keys:bind! git-mode:stash-section-keys "A" pop)
(keys:bind! git-mode:stash-section-keys "SPC" show-or-scroll-up)
(keys:bind! git-mode:stash-section-keys "S-SPC" show-or-scroll-down)
(keys:bind! git-mode:stash-section-keys "DEL" show-or-scroll-down)
(keys:remap! git-mode:stashes-section-keys git-mode:visit-thing show-list)
(keys:remap! git-mode:stashes-section-keys git-mode:delete-thing clear)
(tables:set! git-diff:dwim-targets 'stash %stash-diff)
(tables:set! git-diff:dwim-targets 'stashes %stashes-diff)
(hooks:add! sections worktree-section 0)
(hooks:add! sections index-section 10)
(hooks:add! sections untracked-section 20)
(tables:set! status-line:segments heading (status-line:left 55))

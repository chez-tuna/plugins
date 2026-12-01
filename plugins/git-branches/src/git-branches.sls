#!tuna
(import (git-mode) (git) (with-editor) (transient) (ask) (status-line) (files) (file-watch) (ui) (buffers) (document)
        (views) (layout) (keys) (commands) (modes) (faces) (web) (haml) (hooks) (options) (tables))

(define %self (current-owner))

(define-enumeration order (start-first name-first fallback) %orders)

(define-enumeration push-target (rename local-only none) %push-targets)

(define-enumeration counts (none branches all) %counts)

(define-enumeration display (full backend no-backend) %displays)

(define (%one-of names) (lambda (v) (and (memq v (enum-set->list (enum-set-universe names))) #t)))

(define (%strings? v) (and (list? v) (for-all string? v)))

(options:define-option show-configuration? #t boolean? "Whether the branch menu shows the branch's settings.")

(options:define-option question-order (order start-first) (%one-of (%orders))
  "The order a new branch's questions are asked in, a value of git-branches:order.")

(options:define-option name-suggestions '() %strings? "Names and prefixes offered for a new branch.")

(options:define-option rename-push-target (push-target rename) (%one-of (%push-targets))
  "What renaming a branch does to its push branch, a value of git-branches:push-target.")

(options:define-option refs-commit-counts (counts none) (%one-of (%counts))
  "Which rows of the refs buffer show their count against the focus, a value of git-branches:counts; the buffer sets it locally.")

(options:define-option refs-remote-prefix? #f boolean? "Whether a remote branch's row in the refs buffer names its remote.")

(options:define-option refs-margin-tags? #f boolean?
  "Whether the refs buffer's margin shows each tag's commit's committer and date, as it does for branches.")

(options:define-option refs-descriptions? #f boolean? "Whether a branch's row in the refs buffer shows its description in place of its subject.")

(options:define-option segment-display (display full) (%one-of (%displays))
  "What the status line's branch shows, a value of git-branches:display.")

(options:define-option %focus "HEAD" string? "The ref a refs buffer compares every ref with, set locally.")

(options:define-option %refs-arguments '() %strings? "The arguments a refs buffer passes to its lists, set locally.")

(hooks:define-hook upstream-choosers
  "Procedures of the repository, a new branch's name and its start, each returning the upstream to set, or #f; the first string by depth is set.")

(hooks:define-hook refs-sections
  "Procedures of the repository and the refs buffer's focus, each returning a list of section datums.")

(hooks:define-hook refs-shown? "Predicates of a ref's full name; a ref any entry refuses is not listed in the refs buffer.")

(tables:define-table refs-keymap "Keys in the refs buffer.")

(hooks:define-hook refs-mode-hook "Called in each refs buffer as its mode is set.")

(modes:define-major-mode refs-mode
  (parent git-mode:mode)
  (lighter "Git Refs")
  (keymap refs-keymap)
  (hook refs-mode-hook)
  (plugin-only #t))

(module %internals
  (strip-prefix starts-with? index-of joined remote-of without-remote short-hash)

  (define (starts-with? s prefix)
    (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

  (define (strip-prefix s prefix) (if (starts-with? s prefix) (substring s (string-length prefix) (string-length s)) s))

  (define (index-of s c)
    (let loop ([i 0]) (cond [(fx= i (string-length s)) #f] [(char=? (string-ref s i) c) i] [else (loop (fx+ i 1))])))

  (define (joined items separator)
    (if (null? items) "" (fold-left (lambda (acc s) (string-append acc separator s)) (car items) (cdr items))))

  (define (remote-of remote-branch) (let ([slash (index-of remote-branch #\/)]) (and slash (substring remote-branch 0 slash))))

  (define (without-remote remote-branch)
    (let ([slash (index-of remote-branch #\/)])
      (if slash (substring remote-branch (fx+ slash 1) (string-length remote-branch)) remote-branch)))

  (define (short-hash name) (substring name 0 (fxmin 7 (string-length name)))))

(import %internals)

(define (%current-branch repository) (git:status-branch (git:status repository)))

(define (%local-names repository) (map git:branch-name (git:branches repository "refs/heads")))

(define (%remote-names repository) (git:remote-branches repository))

(define (%refnames repository)
  (git:output-lines (git:query repository '("for-each-ref" "--format=%(refname:short)" "refs/heads" "refs/remotes" "refs/tags"))))

(define (%anything-modified? repository) (pair? (git:status-entries (git:status repository))))

(define (%exists? repository revision)
  (guard (c [(git:failed-condition? c) #f])
    (git:query repository (list "rev-parse" "--verify" "-q" (string-append revision "^{commit}")))
    #t))

(define (%valid-name? repository name)
  (guard (c [(git:failed-condition? c) #f])
    (git:query repository (list "check-ref-format" "--branch" name))
    #t))

(define (same-name-upstream repository branch)
  (unless (git:repository? repository)
    (assertion-violation 'git-branches:same-name-upstream "not a repository" repository))
  (unless (string? branch)
    (assertion-violation 'git-branches:same-name-upstream "not a string" branch))
  (let ([remote (git:config repository (string-append "branch." branch ".remote"))]
        [upstream (git:upstream repository branch)])
    (and remote (not (string=? remote ".")) upstream
         (string=? (strip-prefix upstream (string-append remote "/")) branch)
         (git:merged? repository upstream branch)
         upstream)))

(define (%main-branch repository)
  (let ([locals (%local-names repository)])
    (find (lambda (name) (member name locals))
          (let ([default (git:config repository "init.defaultBranch")])
            (if default (list default "main" "master" "trunk" "development") '("main" "master" "trunk" "development"))))))

(define (prefer-remote-upstream names)
  (unless (%strings? names)
    (assertion-violation 'git-branches:prefer-remote-upstream "not a list of strings" names))
  (lambda (repository branch start)
    (and (member start names) (same-name-upstream repository start))))

(define (adjust-remote-upstream upstream rule)
  (unless (string? upstream)
    (assertion-violation 'git-branches:adjust-remote-upstream "not a string" upstream))
  (unless (procedure? rule)
    (assertion-violation 'git-branches:adjust-remote-upstream "not a procedure" rule))
  (lambda (repository branch start)
    (and (member start (%remote-names repository)) (rule (without-remote start))
         (member upstream (append (%local-names repository) (%remote-names repository))) upstream)))

(define (%git-repository-of b) (and b (buffers:with-buffer b (git-mode:repository))))

(define (%at-point types) (git-mode:value-at-point types))

(define (%branch-at-point) (%at-point '(branch)))

(define (%local-at-point repository)
  (let ([b (%branch-at-point)]) (and b (member b (%local-names repository)) b)))

(define (%remote-at-point repository)
  (let ([b (%branch-at-point)]) (and b (member b (%remote-names repository)) b)))

(define (%read prompt candidates default)
  (let ([answer (ask:line-with-candidates (git-mode:question prompt default) candidates default)])
    (if (and (string=? answer "") default) default answer)))

(define (%choose prompt names default)
  (when (null? names)
    (error 'git-branches "Nothing to choose from"))
  (ask:choice (git-mode:question prompt default)
              (map (lambda (n) (cons n n)) (if (and default (member default names)) (cons default (remove default names)) names))))

(define (%refused-name repository name)
  (cond
    [(member name (%local-names repository)) "conflicts with existing branch"]
    [(not (%valid-name? repository name)) "not a valid branch name"]
    [else #f]))

(define (%read-name repository prompt start)
  (let* ([taken (%local-names repository)]
         [suggestions (append (if (and start (member start (%remote-names repository))) (list (without-remote start)) '())
                              (name-suggestions))])
    (let loop ([complaint #f])
      (let* ([answer (ask:line-with-candidates (string-append (if complaint (string-append "[" complaint "] ") "") prompt ": ")
                                               (filter (lambda (s) (not (member s taken))) suggestions) #f)]
             [refused (%refused-name repository answer)])
        (if refused (loop refused) answer)))))

(define (%default-start repository)
  (or (%local-at-point repository) (%remote-at-point repository) (%at-point '(commit stash)) (%current-branch repository)))

(define (%read-start repository prompt name)
  (let ([candidates (append (list "HEAD") (%refnames repository)
                            (filter (lambda (f) (let ([n (string-length f)]) (and (fx> n 5) (string=? "_HEAD" (substring f (fx- n 5) n)))))
                                    (directory-list (git:repository-git-folder repository))))])
    (%read (string-append prompt (if name (string-append " " name) "") " starting at") candidates (%default-start repository))))

(define (%read-new-branch prompt)
  (let ([repository (git-mode:current-repository)])
    (case (question-order)
      [(name-first)
       (let ([name (%read-name repository (string-append prompt " named") #f)])
         (list name (%read-start repository prompt name)))]
      [else
       (let ([start (%read-start repository prompt #f)])
         (cond
           [(%exists? repository start) (list (%read-name repository "Name for new branch" start) start)]
           [(eq? (question-order) 'fallback) (list start (%read-start repository prompt start))]
           [else (error 'git-branches (string-append "Not a valid starting-point: " start))]))])))

;; A sequence of commands stops at the first that fails, which has said
;; Git error already.
(define (%in-sequence repository thunk)
  (git-mode:call-with-failures-reported repository thunk))

(define (%start! repository arguments)
  (git-mode:start repository arguments (lambda (command) (void)))
  (void))

(define (choose-upstream! repository branch start)
  (unless (git:repository? repository)
    (assertion-violation 'git-branches:choose-upstream! "not a repository" repository))
  (unless (and (string? branch) (string? start))
    (assertion-violation 'git-branches:choose-upstream! "not a branch name and a start" branch start))
  (let ([upstream (exists (lambda (entry) (let ([u (entry repository branch start)]) (and (string? u) u)))
                          (hooks:entries upstream-choosers))])
    (when upstream
      (git:run repository (list "branch" (string-append "--set-upstream-to=" upstream) branch)))))

;; Each repository's configuration and current branch, read by a task
;; and kept for menus, which draw after every batch and must not wait;
;; a command of the repository makes it stale, and it is read again
;; while the old values still show.
(define-record-type %read-settings
  (sealed #t)
  (fields branch config remotes (mutable stale?)))

(define %settings-of (make-hashtable string-hash string=?))

(define %reading (make-hashtable string-hash string=?))

(define %menu-repository #f)

;; A stop unwinds a task through its winders alone, and a pause leaves
;; them too, so the cleanup runs in a winder once the task no longer
;; pauses.
(define (%finally body cleanup)
  (let ([t (current-task)])
    (dynamic-wind void body (lambda () (unless (memq (task-state t) '(paused woken)) (cleanup))))))

(define (%config-pairs bytes)
  (map (lambda (item)
         (let ([newline (index-of item #\newline)])
           (if newline
               (cons (substring item 0 newline) (substring item (fx+ newline 1) (string-length item)))
               (cons item ""))))
       (let split ([i 0] [start 0] [acc '()])
         (cond
           [(fx= i (bytevector-length bytes)) (reverse acc)]
           [(fx= (bytevector-u8-ref bytes i) 0)
            (split (fx+ i 1) (fx+ i 1)
                   (cons (let ([b (make-bytevector (fx- i start))])
                           (bytevector-copy! bytes start b 0 (fx- i start))
                           (utf8->string b))
                         acc))]
           [else (split (fx+ i 1) start acc)]))))

(define (%read-settings! repository)
  (let ([root (git:repository-root repository)])
    (unless (hashtable-contains? %reading root)
      (hashtable-set! %reading root #t)
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (%finally
                (lambda ()
                  (let ([fields (%config-pairs (git:query repository '("config" "--list" "-z")))])
                    (hashtable-set! %settings-of root
                      (make-%read-settings (%current-branch repository) fields (git:remotes repository) #f))))
                (lambda () (hashtable-delete! %reading root))))))))))

(define (%menu-repository-now) (or (%git-repository-of (buffers:current)) %menu-repository))

(define (%settings)
  (let ([r (%menu-repository-now)])
    (and r
         (let ([s (hashtable-ref %settings-of (git:repository-root r) #f)])
           (when (or (not s) (%read-settings-stale? s)) (%read-settings! r))
           s))))

(define (%setting key)
  (let ([s (%settings)])
    (and s (let ([pair (find (lambda (p) (string-ci=? (car p) key)) (reverse (%read-settings-config s)))]) (and pair (cdr pair))))))

(define (%current-branch-read) (let ([s (%settings)]) (and s (%read-settings-branch s))))

;; A setting entry carries the branch its menu is for, or #f for the
;; current branch while the settings are read; "…" is only drawn.
(define (%branch-key branch suffix) (string-append "branch." (or branch "…") "." suffix))

(define (%branch-of who branch)
  (or branch (%current-branch (%menu-repository-now)) (error who "No branch is checked out")))

(define (%remotes) (let ([s (%settings)]) (if s (%read-settings-remotes s) '())))

(define (%stale! repository command)
  (let ([s (hashtable-ref %settings-of (git:repository-root repository) #f)])
    (when s (%read-settings-stale?-set! s #t))))

(define (%set-config! key value)
  (let ([repository (%menu-repository-now)])
    (git-mode:call-with-failures-reported repository (lambda () (git:set-config! repository key value)))))

(define (%read-choice question choices)
  (ask:choice question (map (lambda (c) (cons c c)) choices)))

(define (%variable key description-of choices fallback)
  (transient:variable key (lambda () (description-of)) (lambda () (%setting (description-of))) choices
                      (lambda (value) (%set-config! (description-of) value)) %read-choice fallback))

(define (%branch-variable key branch suffix choices fallback)
  (transient:variable key (lambda () (%branch-key branch suffix)) (lambda () (and branch (%setting (%branch-key branch suffix)))) choices
                      (lambda (value) (%set-config! (%branch-key (%branch-of 'git-branches:set! branch) suffix) value))
                      %read-choice fallback))

(define (%fallback-of key default)
  (lambda ()
    (let ([v (%setting key)])
      (if v (string-append key ":" v) (string-append "default:" default)))))

(define (rebase-variable key branch)
  (unless (string? key)
    (assertion-violation 'git-branches:rebase-variable "not a string" key))
  (unless (or (not branch) (string? branch))
    (assertion-violation 'git-branches:rebase-variable "neither a branch name nor #f" branch))
  (%branch-variable key branch "rebase" '("true" "false") (%fallback-of "pull.rebase" "false")))

(define (%push-remote-variable key branch)
  (%branch-variable key branch "pushRemote" %remotes
                    (lambda () (let ([v (%setting "remote.pushDefault")]) (and v (string-append "remote.pushDefault:" v))))))

(define (%upstream-description branch)
  (lambda ()
    (let ([merge (and branch (%setting (%branch-key branch "merge")))] [remote (and branch (%setting (%branch-key branch "remote")))])
      (if (and merge remote)
          (string-append (%branch-key branch "merge") " " merge " / " (%branch-key branch "remote") " " remote)
          (string-append (%branch-key branch "merge") " unset / " (%branch-key branch "remote") " unset")))))

(define (%description-description branch)
  (lambda ()
    (string-append (%branch-key branch "description") " " (or (and branch (%setting (%branch-key branch "description"))) "unset"))))

(define (%default-upstream repository branch)
  (let ([branches (remove branch (append (%local-names repository) (%remote-names repository)))])
    (or (let ([at (%branch-at-point)]) (and at (member at branches) at))
        (let ([main (%main-branch repository)])
          (and main (or (let ([r (string-append "origin/" main)]) (and (member r branches) r)) (and (member main branches) main))))
        (let ([previous (git:previous-branch repository)]) (and previous (member previous branches) previous)))))

(commands:define-command (toggle-upstream [branch #f])
  "Unsets BRANCH's upstream when it has one, else reads one and sets it; #f is the current branch."
  (let* ([repository (%menu-repository-now)] [branch (%branch-of 'git-branches:toggle-upstream branch)])
    (if (and (git:config repository (string-append "branch." branch ".remote")) (git:config repository (string-append "branch." branch ".merge")))
        (git-mode:call-with-failures-reported repository (lambda () (git:run repository (list "branch" "--unset-upstream" branch))))
        (let ([upstream (%choose "Upstream" (remove branch (append (%local-names repository) (%remote-names repository)))
                                 (%default-upstream repository branch))])
          (git-mode:call-with-failures-reported repository
            (lambda () (git:run repository (list "branch" (string-append "--set-upstream-to=" upstream) branch))))))))

(commands:define-command (edit-description [branch #f])
  "Edits BRANCH's description with git branch --edit-description; #f is the current branch."
  (let* ([repository (%menu-repository-now)] [branch (%branch-of 'git-branches:edit-description branch)])
    (git-mode:start repository (list "branch" "--edit-description" branch) (lambda (command) (void))
                    (with-editor:environment "GIT_EDITOR"))
    (void)))

(define (%branch-entries branch)
  (list (transient:staying-command "d" (%description-description branch) edit-description branch)
        (transient:staying-command "u" (%upstream-description branch) toggle-upstream branch)
        (rebase-variable "r" branch)
        (%push-remote-variable "p" branch)))

(define (%default-entries)
  (list (%variable "R" (lambda () "pull.rebase") '("true" "false") (lambda () "default:false"))
        (%variable "P" (lambda () "remote.pushDefault") %remotes #f)))

(transient:define-menu menu "A branch's settings and the commands that check out, make, rename, reset and delete branches."
  (title "Branch"))

(transient:define-menu configure-menu "A branch's settings, the repository's defaults, and how branches are made."
  (title "Configure"))

(define (%show! repository m branch)
  (set! %menu-repository repository)
  (hashtable-delete! %settings-of (git:repository-root repository))
  (%read-settings! repository)
  (transient:show! m branch))

(commands:define-command (show-menu)
  "Shows the branch menu for the current branch."
  (%show! (git-mode:current-repository) menu #f))

(define (%read-configured)
  (let ([repository (git-mode:current-repository)])
    (%choose "Configure branch" (%local-names repository) (or (%local-at-point repository) (%current-branch repository)))))

(commands:define-command (configure [branch (%read-configured)])
  "Shows the configuration menu of BRANCH."
  (unless (string? branch)
    (assertion-violation 'git-branches:configure "not a string" branch))
  (%show! (git-mode:current-repository) configure-menu branch))

(commands:define-command (configure-current)
  "Shows the configuration menu of the current branch, asking nothing."
  (let* ([repository (git-mode:current-repository)] [branch (%current-branch repository)])
    (unless branch
      (error 'git-branches:configure-current "No branch is checked out"))
    (%show! repository configure-menu branch)))

(define (%read-checkout)
  (let* ([repository (git-mode:current-repository)] [current (%current-branch repository)]
         [at (%at-point '(branch tag commit))]
         [default (or (and at (not (equal? at current))
                           (not (and (not current) (string=? (%commit-of repository at) (%commit-of repository "HEAD"))))
                           at)
                      (let ([p (git:previous-branch repository)]) (and p (not (equal? p current)) p)))])
    (%read "Checkout" (remove current (%refnames repository)) default)))

(define (%commit-of repository revision)
  (car (git:output-lines (git:query repository (list "rev-parse" (string-append revision "^{commit}"))))))

(commands:define-command (checkout [revision (%read-checkout)] [arguments (transient:arguments menu)])
  "Checks out REVISION: a branch becomes the current one, anything else detaches HEAD."
  (unless (string? revision)
    (assertion-violation 'git-branches:checkout "not a string" revision))
  (%start! (git-mode:current-repository) (append '("checkout") arguments (list (strip-prefix revision "heads/")))))

(define (%read-checkout-local)
  (let* ([repository (git-mode:current-repository)] [current (%current-branch repository)] [locals (%local-names repository)]
         [remotes (filter (lambda (r) (not (member (without-remote r) (cons "HEAD" locals)))) (%remote-names repository))]
         [choices (append (remove current locals) remotes)]
         [at (%branch-at-point)]
         [choice (%read "Checkout branch" choices (and at (cond [(member at choices) at]
                                                                [(member (without-remote at) choices) (without-remote at)]
                                                                [else #f])))])
    (cond
      [(member choice remotes) (list (without-remote choice) choice)]
      [(member choice locals) (list choice #f)]
      [else (list choice (%read-start repository "Create" choice))])))

(define (%checkout-local-arguments) (%read-checkout-local))

(commands:define-command (checkout-local [branch+start (%checkout-local-arguments)])
  "Checks out a local branch; makes one from a remote branch, its push remote that remote; or makes one of a new name at a start read."
  (let ([repository (git-mode:current-repository)] [branch (car branch+start)] [start (cadr branch+start)])
    (if (not start)
        (%start! repository (list "checkout" branch))
        (begin
          (when (%anything-modified? repository)
            (error 'git-branches:checkout-local "Cannot checkout when there are uncommitted changes"))
          (%in-sequence repository
            (lambda ()
              (git:run repository (list "checkout" "-b" branch start))
              (choose-upstream! repository branch start)
              (when (member start (%remote-names repository))
                (let ([remote (remote-of start)])
                  (when (and (string=? (without-remote start) branch) (not (equal? remote (git:config repository "remote.pushDefault"))))
                    (git:set-config! repository (string-append "branch." branch ".pushRemote") remote))))))))))

(commands:define-command (create-and-checkout [name+start (%read-new-branch "Create and checkout branch")]
                                              [arguments (transient:arguments menu)])
  "Makes a branch at a start read, and checks it out; from a stash, with git stash branch."
  (let ([repository (git-mode:current-repository)] [name (car name+start)] [start (cadr name+start)])
    (if (and (starts-with? start "stash@{") (char=? (string-ref start (fx- (string-length start) 1)) #\}))
        (%start! repository (list "stash" "branch" name start))
        (%in-sequence repository
          (lambda ()
            (git:run repository (append '("checkout") arguments (list "-b" name start)))
            (choose-upstream! repository name start))))))

(commands:define-command (create [name+start (%read-new-branch "Create branch")])
  "Makes a branch at a start read, staying on the current branch."
  (let ([repository (git-mode:current-repository)] [name (car name+start)] [start (cadr name+start)])
    (%in-sequence repository
      (lambda ()
        (git:run repository (list "branch" name start))
        (choose-upstream! repository name start)))))

(define (%region-from)
  (let ([commits (git-mode:region-values 'commit)]) (and (pair? commits) (car (reverse commits)))))

(define (%spin! who name from checkout?)
  (let* ([repository (git-mode:current-repository)]
         [checkout? (or checkout?
                        (and (%anything-modified? repository)
                             (begin (ask:message "Staying on HEAD due to uncommitted changes") #t)))])
    (when (member name (%local-names repository))
      (error who (string-append "Cannot spin off " name ".  It already exists")))
    (let ([current (%current-branch repository)])
      (%in-sequence repository
        (lambda ()
          (if current
              (let ([tracked (git:upstream repository current)])
                (when from
                  (unless (git:merged? repository from current)
                    (error who (string-append "Cannot spin off " name ".  " from " is not reachable from " current)))
                  (when (and tracked (git:merged? repository from tracked))
                    (error who (string-append "Cannot spin off " name ".  " from " is ancestor of upstream " tracked))))
                (git:run repository (if checkout? (list "checkout" "-b" name current) (list "branch" name current)))
                (choose-upstream! repository name current)
                (let ([base (and tracked (if from (string-append from "^")
                                             (let ([out (git:output-lines (git:query repository (list "merge-base" current tracked)))])
                                               (and (pair? out) (car out)))))])
                  (when (and base (not (string=? (car (git:output-lines (git:query repository (list "rev-parse" base))))
                                                  (car (git:output-lines (git:query repository (list "rev-parse" current)))))))
                    (if checkout?
                        (git:run repository (list "update-ref" "-m" (string-append "reset: moving to " base)
                                                  (string-append "refs/heads/" current) base))
                        (git:run repository (list "reset" "--hard" base))))))
              (git:run repository (if checkout? (list "checkout" "-b" name) (list "branch" name)))))))))

(commands:define-command (spin-off [name (ask:line "Spin off branch: ")] [from (%region-from)])
  "Moves the current branch's unpushed commits onto a new branch NAME, which is checked out."
  (%spin! 'git-branches:spin-off name from #t))

(commands:define-command (spin-out [name (ask:line "Spin out branch: ")] [from (%region-from)])
  "Moves the current branch's unpushed commits onto a new branch NAME, staying on the current branch."
  (%spin! 'git-branches:spin-out name from #f))

(define (%push-branch repository branch)
  (let ([remote (git:push-remote repository branch)])
    (and remote (let ([target (string-append remote "/" branch)]) (and (member target (%remote-names repository)) target)))))

(define (%read-rename)
  (let* ([repository (git-mode:current-repository)]
         [old (%choose "Rename branch" (%local-names repository) (or (%local-at-point repository) (%current-branch repository)))])
    (list old (ask:line (string-append "Rename branch '" old "' to: ")))))

(commands:define-command (rename [old+new (%read-rename)] [force (commands:prefix-argument)])
  "Renames a branch, with -M under C-u; moves its push remote and, as git-branches:rename-push-target says, renames it there."
  (let ([repository (git-mode:current-repository)] [old (car old+new)] [new (cadr old+new)])
    (when (string=? old new)
      (error 'git-branches:rename "Old and new branch names are the same"))
    (%in-sequence repository
      (lambda ()
        (git:run repository (list "branch" (if force "-M" "-m") old new))
        ;; As Magit's magit-branch-rename, the settings are read after the
        ;; rename, which moved the old name's to the new one.
        (unless (eq? (rename-push-target) 'none)
          (let ([remote (git:push-remote repository old)]
                [old-specified (git:config repository (string-append "branch." old ".pushRemote"))])
            (when (and old-specified (or force (not (git:config repository (string-append "branch." new ".pushRemote")))))
              (git:set-config! repository (string-append "branch." new ".pushRemote") old-specified))
            (when (and (eq? (rename-push-target) 'rename) (equal? (git:push-remote repository new) remote))
              (let ([old-target (%push-branch repository old)] [new-target (%push-branch repository new)]
                    [remote (git:push-remote repository new)])
                (when (and old-target (not new-target)
                           (ask:y-or-n? (string-append "Also rename \"" old "\" to \"" new "\" on \"" remote "\"? ")))
                  (git:run repository (list "push" "-v" remote (string-append old-target ":refs/heads/" new)
                                            (string-append ":refs/heads/" old))))))))
        (git:set-config! repository (string-append "branch." old ".pushRemote") #f)))))

(define (%read-reset)
  (let* ([repository (git-mode:current-repository)]
         [branch (%choose "Reset branch" (%local-names repository) (or (%local-at-point repository) (%current-branch repository)))])
    (list branch
          (%read (string-append "Reset " branch " to") (remove branch (%refnames repository))
                 (or (let ([at (%at-point '(branch commit))]) (and at (not (equal? at branch)) at))
                     (git:upstream repository branch)
                     (let ([current (%current-branch repository)]) (and (not (equal? current branch)) current)))))))

(commands:define-command (reset [branch+to (%read-reset)] [set-upstream (commands:prefix-argument)])
  "Moves a branch to another commit: the current one with git reset --hard, asking over changes; with C-u, the target becomes its upstream."
  (let ([repository (git-mode:current-repository)] [branch (car branch+to)] [to (cadr branch+to)])
    (if (equal? branch (%current-branch repository))
        (begin
          (when (and (%anything-modified? repository)
                     (not (ask:yes-or-no? "Uncommitted changes will be lost.  Proceed? ")))
            (error 'git-branches:reset "Abort"))
          (%in-sequence repository (lambda () (git:run repository (list "reset" "--hard" to "--")))))
        (%in-sequence repository
          (lambda () (git:run repository (list "update-ref" "-m" (string-append "reset: moving to " to) (string-append "refs/heads/" branch) to)))))
    (when (and set-upstream (member to (append (%local-names repository) (%remote-names repository))))
      (%in-sequence repository
        (lambda ()
          (git:run repository (list "branch" (string-append "--set-upstream-to=" to) branch))
          (choose-upstream! repository branch to))))))

(define (%read-delete)
  (let ([selected (git-mode:region-values 'branch)])
    (if (fx> (length selected) 1)
        (if (ask:y-or-n? (git-mode:question-with-items selected (format "Delete ~a branches? " (length selected))))
            selected
            (error 'git-branches:delete "Abort"))
        (let* ([repository (git-mode:current-repository)] [current (%current-branch repository)]
               [names (append (%local-names repository) (filter (lambda (r) (not (string=? (without-remote r) "HEAD"))) (%remote-names repository)))]
               [default (or (let ([at (%branch-at-point)]) (and at (member at names) at))
                            (let ([p (git:previous-branch repository)]) (and p (member p names) p)))])
          (list (%choose (if (commands:prefix-argument) "Force delete branch" "Delete branch") names default))))))

(define (%ambiguous? repository name)
  (fx> (length (git:output-lines (git:query repository (list "for-each-ref" "--format=%(refname)"
                                                     (string-append "refs/heads/" name) (string-append "refs/remotes/" name)
                                                     (string-append "refs/tags/" name)))))
       1))

;; As Magit's magit-branch-merged-p. A target of #t is any other local
;; branch, since a checked-out branch is always merged into itself.
(define (%merged? repository branch target)
  (and (let ([upstream (and (member branch (%local-names repository)) (git:upstream repository branch))])
         (or (not upstream) (git:merged? repository branch upstream)))
       (cond
         [(eq? target #t)
          (pair? (remove branch (map git:branch-name (git:branches repository "refs/heads" (list (string-append "--contains=" branch))))))]
         [(or target (%current-branch repository)) => (lambda (into) (git:merged? repository branch into))]
         [else #f])))

(define (%short repository revision)
  (car (git:output-lines (git:query repository (list "rev-parse" "--short" revision)))))

(define (%unset-push-remote! repository branch)
  (git:set-config! repository (string-append "branch." branch ".pushRemote") #f))

(define (%delete-remote! repository branches force)
  (let* ([remote (remote-of (car branches))]
         [refs (map (lambda (b) (string-append "refs/remotes/" b)) branches)])
    (if (git-mode:confirmed? (git-mode:confirmation delete-branch-on-remote)
                           (if (null? (cdr branches))
                               (string-append "Deleting local " (car refs) ".  Also delete on " remote "? ")
                               (git-mode:question-with-items refs (format "Deleting ~a local refs.  Also delete on ~a? " (length refs) remote))))
        (begin
          (for-each (lambda (ref) (ask:message (string-append "Delete " ref " (was " (%short repository ref) ")"))) refs)
          (git-mode:start repository
          (append (list "push" "--delete") (if force '("--no-verify") '()) (list remote)
                  (map (lambda (b) (string-append "refs/heads/" (without-remote b))) branches))
          (lambda (command)
            (when (eqv? (git:command-exit command) 1)
              (git-mode:handle-failure! command)
              (ask:message "Some remote branches no longer exist.  Deleting just the local tracking refs instead...")
              (call-as-owner %self
                (lambda ()
                  (spawn-task
                    (lambda (restore)
                      ;; As Magit's magit-delete-remote-branch-sentinel: git
                      ;; also exits 1 when the remote refuses, and then the
                      ;; branch is still there.
                      (%in-sequence repository
                        (lambda ()
                          (let ([on-remote (map (lambda (pair) (string-append "refs/remotes/" remote "/" (strip-prefix (car pair) "refs/heads/")))
                                                (git-mode:ls-remote repository remote '("refs/heads/*")))])
                            (for-each (lambda (ref) (unless (or (member ref on-remote) (not (%exists? repository ref)))
                                                      (git:run repository (list "update-ref" "-d" ref))))
                                      refs))))))))))))
        (%in-sequence repository
          (lambda ()
            (for-each
              (lambda (ref)
                (ask:message (string-append "Delete " ref " (was " (%short repository ref) ")"))
                (git:run repository (list "update-ref" "-d" ref)))
              refs))))))

(define (%delete-current! repository branch force)
  (let* ([upstream (same-name-upstream repository branch)]
         [target (if (and upstream (not (equal? upstream branch))) upstream (%main-branch repository))]
         [target (and target (not (equal? target branch)) target)]
         [choice (ask:multiple-choice (string-append "Branch " branch " is checked out.  ")
                   (append (list (ask:option "d" "detach HEAD & delete" 'detach))
                           (if target (list (ask:option "c" (string-append "checkout " target " & delete") 'target)) '())
                           (list (ask:option "a" "abort" 'abort))))])
    (when (eq? choice 'abort)
      (error 'git-branches:delete "Abort"))
    (unless (or force (%merged? repository branch (if (eq? choice 'target) target #t)))
      (git-mode:confirm (git-mode:confirmation delete-unmerged-branch) (string-append "Delete unmerged branch " branch "? ")))
    (%in-sequence repository
      (lambda ()
        (git:run repository (if (eq? choice 'target) (list "checkout" target) (list "checkout" "--detach")))
        (%unset-push-remote! repository branch)
        (git:run repository (list "branch" "-D" branch))))))

;; As Magit's magit-branch-delete.
(commands:define-command (delete [branches (%read-delete)] [force (commands:prefix-argument)])
  "Deletes branches: an unmerged one after asking, the current one after leaving it, a remote one on its remote too when asked."
  (unless (and (%strings? branches) (pair? branches))
    (assertion-violation 'git-branches:delete "not a list of branch names" branches))
  (let* ([repository (git-mode:current-repository)]
         [unmerged (if force '() (filter (lambda (b) (not (%merged? repository b #f))) branches))]
         [agreed? (and (pair? unmerged)
                       (git-mode:confirmed? (git-mode:confirmation delete-unmerged-branch)
                                            (if (null? (cdr unmerged))
                                                (string-append "Delete unmerged branch " (car unmerged) "? ")
                                                (git-mode:question-with-items unmerged (format "Delete ~a unmerged branches? " (length unmerged))))))]
         [branches (if (and (pair? unmerged) (not agreed?)) (filter (lambda (b) (not (member b unmerged))) branches) branches)]
         [force (or (and force #t) agreed?)])
    (when (null? branches)
      (error 'git-branches:delete "Abort"))
    (for-each (lambda (b) (when (%ambiguous? repository b) (error 'git-branches:delete (string-append b " is ambiguous; please cleanup using git directly"))))
              branches)
    (cond
      [(member (car branches) (%remote-names repository)) (%delete-remote! repository branches force)]
      [(pair? (cdr branches))
       (let ([branches (remove (%current-branch repository) branches)])
         (%in-sequence repository
           (lambda ()
             (for-each (lambda (b) (%unset-push-remote! repository b)) branches)
             (git:run repository (append (list "branch" (if force "-D" "-d")) branches)))))]
      [(equal? (car branches) (%current-branch repository)) (%delete-current! repository (car branches) force)]
      [else
       (%in-sequence repository
         (lambda ()
           (%unset-push-remote! repository (car branches))
           (git:run repository (list "branch" (if force "-D" "-d") (car branches)))))])))

(define (%draw-styled node view)
  (haml (:span ([data-face (document:node-attribute node 'face)]) (views:draw-children view node))))

(buffers:define-kind %styled (inline) (draw %draw-styled))

(define (%face face . content) (apply %styled `((face . ,(if (symbol? face) (symbol->string face) face))) content))

(define (%label ref kind name) (git-mode:ref-label `((ref . ,ref) (kind . ,kind)) name))

(define (%branch-margin br) (git-mode:margin (git:branch-full-name br) (git:branch-committer-time br) (git:branch-committer br)))

;; The counts are drawn, not text, as the status buffer's are, so a
;; copied row holds none.
(define (%draw-counts node view)
  (let* ([ahead (document:node-attribute node 'ahead)] [behind (document:node-attribute node 'behind)]
         [up (if (eqv? ahead 0) '() (haml (:span ([data-face "git-branches.counts"]) "↑" ahead)))]
         [down (if (eqv? behind 0) '() (haml (:span ([data-face "git-branches.counts"]) "↓" behind)))])
    (haml (:span.git-branches-counts ([aria-hidden "true"]) up down))))

(buffers:define-kind %drawn-counts (inline) (draw %draw-counts))

(buffers:define-kind %line)

(define (%text-line . content) (apply %line '() (append content '("\n"))))

(define %cherries (make-weak-eq-hashtable))

(define (%cherries-of b) (or (eq-hashtable-ref %cherries b #f) (let ([t (make-hashtable string-hash string=?)]) (eq-hashtable-set! %cherries b t) t)))

(define (%padding width text) (make-string (fxmax 1 (fx- width (string-length text))) #\space))

(define (%row-body b ref)
  (let ([found (hashtable-ref (%cherries-of b) ref 'unread)])
    (cond
      [(pair? found)
       (map (lambda (c)
              (git-mode:commit-section `((type . commit) (value . ,(git:cherry-name c)))
                (list (if (git:cherry-equivalent? c) "-" "+") " " (%face "git-status.hash" (git:cherry-name c)) " " (git:cherry-subject c))))
            found)]
      [(null? found) '()]
      [else (list (%text-line (%face faces:shadow "…")))])))

(define (%count-column repository focus ref tag?)
  (let ([which (refs-commit-counts)])
    (if (or (eq? which 'none) (and tag? (eq? which 'branches)))
        '()
        (let* ([out (git:output-lines (git:query repository (list "rev-list" "--left-right" "--count" (string-append focus "..." ref) "--")))]
               [counts (and (pair? out) (let ([tab (index-of (car out) #\tab)]) (and tab (cons (string->number (substring (car out) 0 tab)) (string->number (substring (car out) (fx+ tab 1) (string-length (car out))))))))]
               [text (cond
                       [(not counts) ""]
                       [(and (eqv? (car counts) 0) (eqv? (cdr counts) 0)) "="]
                       [(eqv? (car counts) 0) (string-append "<" (number->string (cdr counts)))]
                       [else (string-append (number->string (car counts)) ">")])])
          (list (string-append (make-string (fxmax 0 (fx- 4 (string-length text))) #\space) text " "))))))

(define (%focus-mark focus branch current?)
  (cond
    [(and (string=? focus "HEAD") current?) (%face "git-branches.refs-focus" "@")]
    [(string=? focus branch) (%face "git-branches.refs-focus" "*")]
    [else " "]))

(define (%shown? full-name) (for-all (lambda (entry) (entry full-name)) (hooks:entries refs-shown?)))

(define (%list-datum maker attributes title rows)
  (list (apply maker attributes (format "~a (~a)" title (length rows)) (append rows '("")))))

(define (error-section repository focus)
  (let ([e (git-mode:last-error repository)])
    (if e
        (list (%text-line (%face "git-status.header" "GitError! ") (%face faces:error e) "  [Type $ for details]"))
        '())))

(define (description-section repository focus)
  (let* ([branch (%current-branch repository)]
         [description (and branch (git:config repository (string-append "branch." branch ".description")))])
    (if description
        (let ([lines (let loop ([i 0] [start 0] [acc '()])
                       (cond
                         [(fx= i (string-length description)) (reverse (if (fx< start i) (cons (substring description start i) acc) acc))]
                         [(char=? (string-ref description i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring description start i) acc))]
                         [else (loop (fx+ i 1) start acc)]))])
          (list (apply ui:section `((type . description) (value . ,branch))
                       (list (%label (string-append "refs/heads/" branch) (git-mode:ref-kind current) branch) ": " (if (pair? lines) (car lines) ""))
                       (append (if (pair? lines) (cdr lines) '()) '("")))))
        '())))

(define (%local-width branches)
  (fxmin 32 (fxmax 16 (fold-left (lambda (w b) (fxmax w (string-length (git:branch-name b)))) 0 branches))))

(define (local-section repository focus)
  (let* ([b (buffers:current)] [arguments (%refs-arguments)]
         [branches (filter (lambda (br) (%shown? (git:branch-full-name br))) (git:branches repository "refs/heads" arguments))]
         [width (%local-width branches)] [head (git:status-head (git:status repository))]
         [detached (if (and head (not (exists git:branch-current? branches)))
                       (list (%text-line (%focus-mark focus "HEAD" #t) " " (%face "git-status.hash" (short-hash head)) " (detached)"))
                       '())]
         [rows (map (lambda (br)
                      (let* ([name (git:branch-name br)] [upstream (git:branch-upstream br)]
                             [description (and (refs-descriptions?) (git:config repository (string-append "branch." name ".description")))])
                        (apply git-mode:branch-section `((type . branch) (value . ,name) (hidden . #t))
                               (append (list (%branch-margin br))
                                       (%count-column repository focus name #f)
                                       (list (%focus-mark focus name (git:branch-current? br)) " "
                                             (%label (git:branch-full-name br) (if (git:branch-current? br) (git-mode:ref-kind current) (git-mode:ref-kind local)) name))
                                       (if (and (eqv? (git:branch-ahead br) 0) (eqv? (git:branch-behind br) 0))
                                           '()
                                           (list (%drawn-counts `((ahead . ,(git:branch-ahead br)) (behind . ,(git:branch-behind br))))))
                                       (list (%padding (fx+ width 1) name))
                                       (if upstream
                                           (list (if (git:branch-gone? br)
                                                     (%face "git-branches.upstream-gone" upstream)
                                                     (let ([ref (git:ref-facts-upstream (git-mode:buffer-ref-facts b) (git:branch-full-name br))])
                                                       (%label ref (if (string=? (substring ref 0 11) "refs/heads/") (git-mode:ref-kind local) (git-mode:ref-kind remote))
                                                               upstream)))
                                                 " ")
                                           '())
                                       (list (if description (%face "git-branches.description" (car (git:output-lines (string->utf8 description))))
                                                 (git:branch-subject br))))
                               (%row-body b name))))
                    branches)])
    (if (and (null? branches) (null? detached))
        '()
        (%list-datum ui:section '((type . local) (value . #f)) "Branches" (append detached rows)))))

(define (remote-sections repository focus)
  (let ([b (buffers:current)] [arguments (%refs-arguments)])
    (apply append
      (map (lambda (remote)
             (let* ([all (filter (lambda (br) (%shown? (git:branch-full-name br)))
                                 (git:branches repository (string-append "refs/remotes/" remote) arguments))]
                    [head (find git:branch-symbolic? all)]
                    [branches (remp git:branch-symbolic? all)]
                    [width (%local-width branches)]
                    [urls (append (git:config-all repository (string-append "remote." remote ".url"))
                                  (git:config-all repository (string-append "remote." remote ".pushurl")))]
                    [rows (map (lambda (br)
                                 (let* ([full (string-append remote "/" (git:branch-name br))]
                                        [shown (if (refs-remote-prefix?) full (git:branch-name br))])
                                   (apply git-mode:branch-section `((type . branch) (value . ,full) (hidden . #t))
                                          (append (list (%branch-margin br))
                                                  (%count-column repository focus full #f)
                                                  (list (%focus-mark focus full #f) " "
                                                        (%label (git:branch-full-name br)
                                                                (if (and head (equal? (git:branch-upstream head) full)) (git-mode:ref-kind remote-head) (git-mode:ref-kind remote))
                                                                shown)
                                                        (%padding (fx+ width 1) shown) (git:branch-subject br)))
                                          (%row-body b full))))
                               branches)])
               (list (apply git-mode:remote-section `((type . remote) (value . ,remote))
                            (format "Remote ~a (~a) (~a)" remote (joined urls ", ") (length rows))
                            (append rows '(""))))))
           (git:remotes repository)))))

(define (tags-section repository focus)
  (let* ([b (buffers:current)]
         [tags (filter (lambda (t) (%shown? (string-append "refs/tags/" (git:tag-name t)))) (git:tags repository))]
         [width (fxmin 32 (fxmax 16 (fold-left (lambda (w t) (fxmax w (string-length (git:tag-name t)))) 0 tags)))])
    (if (null? tags)
        '()
        (%list-datum ui:section '((type . tags) (value . #f)) "Tags"
          (map (lambda (t)
                 (apply git-mode:tag-section `((type . tag) (value . ,(git:tag-name t)) (hidden . #t))
                        (append (if (refs-margin-tags?)
                                    (list (git-mode:margin (git:tag-name t) (git:tag-committer-time t) (git:tag-committer t)))
                                    '())
                                (%count-column repository focus (git:tag-name t) #t)
                                (list (%focus-mark focus (git:tag-name t) #f) " " (%label (string-append "refs/tags/" (git:tag-name t)) (git-mode:ref-kind tag) (git:tag-name t))
                                      (%padding (fx+ width 1) (git:tag-name t)) (git:tag-subject t)))
                        (%row-body b (git:tag-name t))))
               tags)))))

(define (%refresh-refs! b)
  (buffers:with-buffer b
    (let ([repository (git-mode:repository)] [focus (%focus)])
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (apply append (map (lambda (entry) (entry repository focus)) (hooks:entries refs-sections)))))))

;; As Magit computes a row's cherries only when its section is shown, a
;; task reads them and the buffer is drawn again.
(define (%cherries-shown view section)
  (let ([b (views:buffer view)])
    (when (and (eq? (modes:major-mode b) refs-mode) (memq (ui:section-type section) '(branch tag)))
      (let* ([ref (ui:section-value section)] [table (%cherries-of b)])
        (unless (hashtable-contains? table ref)
          (hashtable-set! table ref #f)
          (call-as-owner %self
            (lambda ()
              (spawn-task
                (lambda (restore)
                  (let* ([repository (buffers:with-buffer b (git-mode:repository))] [focus (buffers:with-buffer b (%focus))]
                         [commits (git:cherries repository focus ref)])
                    (hashtable-set! table ref commits)
                    (when (null? commits) (ask:message (string-append "No cherries for " ref)))
                    (when (buffers:live? b) (git-mode:refresh-buffer b))))))))))))

(define (%refs-buffer repository) (git-mode:buffer repository "git-refs" refs-mode %refresh-refs!))

;; git takes the word after a bare --merged as its commit, so the
;; switches that mean HEAD name it.
(define (%for-each-ref-arguments arguments)
  (map (lambda (a) (cond [(string=? a "--merged") "--merged=HEAD"] [(string=? a "--no-merged") "--no-merged=HEAD"] [else a])) arguments))

(define (%set-focus! b focus arguments)
  (buffers:with-buffer b
    (call-as-owner %self (lambda () (options:set-local! %focus focus %refs-arguments (%for-each-ref-arguments arguments)))))
  (hashtable-clear! (%cherries-of b))
  (git-mode:refresh-buffer b))

(transient:define-menu refs-menu "What the refs buffer lists and the ref it compares them with."
  (title "Show refs")
  (arguments %refs-arguments))

(commands:define-command (show-refs [choose (commands:prefix-argument)])
  "Shows the refs buffer comparing every ref with HEAD; in the refs buffer, or with C-u, shows its menu."
  (let ([b (buffers:current)])
    (if (or choose (and b (eq? (modes:major-mode b) refs-mode)))
        (transient:show! refs-menu)
        (let ([refs (%refs-buffer (git-mode:current-repository))])
          (%set-focus! refs "HEAD" (buffers:with-buffer refs (%refs-arguments)))
          (git-mode:show-buffer! refs)))))

(define (%compare! focus arguments)
  (let* ([b (buffers:current)]
         [refs (if (eq? (modes:major-mode b) refs-mode) b (%refs-buffer (git-mode:current-repository)))])
    (%set-focus! refs focus arguments)
    (unless (eq? refs b) (git-mode:show-buffer! refs))))

(commands:define-command (compare-with-head [arguments (transient:arguments refs-menu)])
  "Shows the refs buffer comparing every ref with HEAD."
  (%compare! "HEAD" arguments))

(commands:define-command (compare-with-current [arguments (transient:arguments refs-menu)])
  "Shows the refs buffer comparing every ref with the current branch."
  (%compare! (or (%current-branch (git-mode:current-repository)) "HEAD") arguments))

(define (%read-compared)
  (let ([repository (git-mode:current-repository)])
    (%read "Compare with" (%refnames repository) (or (%at-point '(branch tag)) (%current-branch repository)))))

(commands:define-command (compare-with-other [ref (%read-compared)] [arguments (transient:arguments refs-menu)])
  "Shows the refs buffer comparing every ref with REF."
  (%compare! ref arguments))

(define (%read-counts)
  (ask:multiple-choice "Show commit counts for "
    (list (ask:option "a" "all refs" (counts all)) (ask:option "b" "branches only" (counts branches)) (ask:option "n" "nothing" (counts none)))))

(commands:define-command (set-commit-counts [which (%read-counts)])
  "Sets which rows of this refs buffer show their count against the focus."
  (unless ((%one-of (%counts)) which)
    (assertion-violation 'git-branches:set-commit-counts "not a git-branches:counts" which))
  (let ([b (buffers:current)])
    (unless (eq? (modes:major-mode b) refs-mode)
      (error 'git-branches:set-commit-counts "Not in a refs buffer"))
    (buffers:with-buffer b (call-as-owner %self (lambda () (options:set-local! refs-commit-counts which))))
    (git-mode:refresh-buffer b)))

(define %file-of (make-weak-eq-hashtable))

(define %shown (make-weak-eq-hashtable))

(define-record-type %watched
  (sealed #t)
  (fields repository watch (mutable again?) (mutable running?)))

(define %watches (make-hashtable string-hash string=?))

(define (%marks state)
  (case state
    [(up-to-date) "-"]
    [(modified) ":"]
    [(added) "@"]
    [(conflict removed) "!"]
    [(missing) "?"]
    [else #f]))

(define (show-segment view)
  (let* ([b (views:buffer view)] [shown (and b (eq-hashtable-ref %shown b #f))] [mark (and shown (%marks (cdr shown)))])
    (and mark
         (case (segment-display)
           [(backend) "Git"]
           [(no-backend) (string-append mark (car shown))]
           [else (string-append "Git" mark (car shown))]))))

(define (%buffers-of root)
  (filter (lambda (b) (let ([f (eq-hashtable-ref %file-of b #f)]) (and f (buffers:live? b) (string=? root (git:repository-root (car f))))))
          (vector->list (hashtable-keys %file-of))))

;; A refresh asked for while one runs runs again after it, so a burst of
;; changes reads the repository once more, not once each.
(define (%refresh-segments! root)
  (let ([w (hashtable-ref %watches root #f)])
    (when w
      (if (%watched-running? w)
          (%watched-again?-set! w #t)
          (begin
            (%watched-running?-set! w #t)
            (call-as-owner %self
              (lambda ()
                (spawn-task
                  (lambda (restore)
                    (%finally
                      (lambda ()
                        (let loop ()
                          (%watched-again?-set! w #f)
                          (let* ([repository (%watched-repository w)] [buffers (%buffers-of root)])
                            (if (null? buffers)
                                (begin (file-watch:unwatch! (%watched-watch w)) (hashtable-delete! %watches root))
                                (let* ([status (git:status repository)]
                                       [where (or (git:status-branch status) (let ([h (git:status-head status)]) (and h (short-hash h))) "")]
                                       [states (git:file-states repository (map (lambda (b) (cdr (eq-hashtable-ref %file-of b #f))) buffers))])
                                  (for-each (lambda (b state) (eq-hashtable-set! %shown b (cons where (cdr state)))) buffers states))))
                          (when (%watched-again? w) (loop))))
                      (lambda () (%watched-running?-set! w #f))))))))))))

(define (%watch! repository)
  (let ([root (git:repository-root repository)])
    (unless (hashtable-contains? %watches root)
      (let* ([folder (git:repository-git-folder repository)]
             [watch (file-watch:watch! (substring folder 0 (fx- (string-length folder) 1))
                      (lambda (entry kind)
                        (when (or (memq kind '(unknown)) (member entry (list (string-append folder "HEAD") (string-append folder "index"))))
                          (%refresh-segments! root))))])
        (hashtable-set! %watches root (make-%watched repository watch #f #f))))))

(define (%note-file! b)
  (let ([path (files:path b)])
    (when path
      (let* ([slash (let loop ([i (fx- (string-length path) 1)]) (if (char=? (string-ref path i) #\/) i (loop (fx- i 1))))]
             [repository (git:find-repository (substring path 0 (fxmax 1 slash)))])
        (if repository
            (let ([root (git:repository-root repository)])
              (eq-hashtable-set! %file-of b (cons repository (strip-prefix path root)))
              (%watch! repository)
              (%refresh-segments! root))
            (begin (eq-hashtable-delete! %file-of b) (eq-hashtable-delete! %shown b)))))))

(define (%file-changed b)
  (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%note-file! b))))))

(define (%command-ended repository command) (%refresh-segments! (git:repository-root repository)))

(tables:define-table segment-keys "Clicks on the status line's branch.")

(commands:define-command (segment-menu [event (keys:command-event)])
  "Shows the branch menu for the repository of the clicked view's file, in that view."
  (let* ([v (layout:part-view (views:posn-node (keys:event-end event)))] [b (and v (views:buffer v))]
         [file (and b (eq-hashtable-ref %file-of b #f))])
    (when file
      (layout:select! v)
      (%show! (car file) menu #f))))

(status-line:define-segment segment (show show-segment) (keymap segment-keys))

(define (%when-configurable entries)
  (let ([s (%settings)])
    (if (and (show-configuration?) (or (not s) (%read-settings-branch s))) (entries) '())))

(transient:add-computed! menu (lambda () (string-append "Configure " (or (%current-branch-read) "…")))
  (lambda () (%when-configurable (lambda () (%branch-entries (%current-branch-read))))))
(transient:add-computed! menu "Configure repository defaults" (lambda () (%when-configurable %default-entries)))
(transient:add! menu "Checkout"
  (transient:command "b" "branch/revision" checkout)
  (transient:command "l" "local branch" checkout-local)
  (transient:command "c" "new branch" create-and-checkout)
  (transient:command "s" "new spin-off" spin-off))
(transient:add! menu "Create"
  (transient:command "n" "new branch" create)
  (transient:command "S" "new spin-out" spin-out))
(transient:add! menu "Do"
  (transient:command "C" "configure..." configure)
  (transient:command "m" "rename" rename)
  (transient:command "x" "reset" reset)
  (transient:command "k" "delete" delete))
(transient:add-computed! configure-menu (lambda () (string-append "Configure " (or (transient:scope) "…")))
  (lambda () (%branch-entries (transient:scope))))
(apply transient:add! configure-menu "Configure repository defaults" (%default-entries))
(transient:add! configure-menu "Configure branch creation"
  (%variable "a m" (lambda () "branch.autoSetupMerge") '("always" "true" "false") (lambda () "default:true"))
  (%variable "a r" (lambda () "branch.autoSetupRebase") '("always" "local" "remote" "never") (lambda () "default:never")))
(transient:add! refs-menu "Arguments"
  (transient:valued-switch "- c" "Contains" "--contains=" (lambda (q) (ask:line q)))
  (transient:valued-switch "- M" "Merged" "--merged=" (lambda (q) (ask:line q)))
  (transient:switch "- m" "Merged to HEAD" "--merged")
  (transient:valued-switch "- N" "Not merged" "--no-merged=" (lambda (q) (ask:line q)))
  (transient:switch "- n" "Not merged to HEAD" "--no-merged")
  (transient:valued-switch "- s" "Sort" "--sort="
    (lambda (q) (ask:choice q (map (lambda (s) (cons s s)) '("-committerdate" "-authordate" "committerdate" "authordate"))))))
(transient:add! refs-menu "Actions"
  (transient:command "y" "Show refs, comparing them with HEAD" compare-with-head)
  (transient:command "c" "Show refs, comparing them with current branch" compare-with-current)
  (transient:command "o" "Show refs, comparing them with other branch" compare-with-other)
  (transient:command "r" "Change the commit counts shown" set-commit-counts))
(transient:add! git-mode:dispatch-menu #f
  (transient:command "b" "Branch" show-menu)
  (transient:command "y" "Show Refs" show-refs))
(keys:bind! git-mode:keymap "b" show-menu)
(keys:bind! git-mode:keymap "y" show-refs)
(keys:bind! refs-keymap "y" show-refs)
(keys:bind! refs-keymap "C-y" set-commit-counts)
(keys:bind! refs-keymap "L" git-mode:show-margin-menu)
(transient:add-computed! git-mode:margin-menu "Margin"
  (lambda () (if (eq? (modes:major-mode (buffers:current)) refs-mode) (list (transient:command "c" "Show commit counts" set-commit-counts)) '())))
(tables:set! git-mode:margins refs-mode (git-mode:margin-settings (git-mode:margin-parts author) (git-mode:margin-style age) 18))
(keys:remap! git-mode:branch-section-keys git-mode:delete-thing delete)
(keys:bind! git-mode:branch-section-keys "R" rename)
(keys:bind! segment-keys "<mouse-1>" segment-menu)
(keys:bind! segment-keys "<down-mouse-1>" keys:ignore)
(hooks:add! refs-sections error-section 0)
(hooks:add! refs-sections description-section 10)
(hooks:add! refs-sections local-section 20)
(hooks:add! refs-sections remote-sections 30)
(hooks:add! refs-sections tags-section 40)
(hooks:add! ui:section-shown %cherries-shown)
(hooks:add! files:after-visit %file-changed)
(hooks:add! files:after-save %file-changed)
(hooks:add! files:after-revert %file-changed)
(hooks:add! git:command-ended %command-ended)
(hooks:add! git:command-ended %stale!)
(tables:set! status-line:segments segment (status-line:right 35))
(tables:set! web:stylesheets 'git-branches "git-branches/git-branches.css")

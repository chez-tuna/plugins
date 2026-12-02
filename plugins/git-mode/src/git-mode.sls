#!tuna
(import (git) (diff) (diff-sections) (processes) (runs) (with-editor) (ui) (buffers) (document) (views) (layout) (modes) (keys)
        (commands) (transient) (files) (browse-url) (web) (haml) (ask) (status-line) (program-requests) (askpass) (hooks)
        (options) (tables) (saved))

(define %self (current-owner))

(define-enumeration saving (ask save never) %savings)

(define-enumeration confirmation
  (discard trash delete resurrect rename reverse stage-all-changes unstage-all-changes kill-process set-and-push
   delete-unmerged-branch delete-branch-on-remote pop-stash drop-stash drop-stashes stash-apply-3way prune-stale-refspecs
   abort-merge abort-rebase abort-cherry-pick abort-revert merge-dirty rebase-published amend-published
   remove-modules remove-dirty-modules trash-module-gitdirs reset-bisect)
  %confirmations)

(define (%one-of names) (lambda (v) (and (memq v (enum-set->list (enum-set-universe names))) #t)))

(options:define-option repository #f (lambda (v) (or (not v) (git:repository? v)))
  "The buffer's repository, set locally in each Git buffer.")

(options:define-option save-repository-buffers (saving ask) (%one-of (%savings))
  "Before a refresh, whether to save modified buffers visiting files of the repository: ask asks for each, save saves without asking, never leaves them.")

(options:define-option revert-buffers? #t boolean?
  "Whether, after a command, unmodified buffers whose files changed on disk are reverted.")

(options:define-option no-confirm (list (confirmation set-and-push))
  (lambda (v) (and (list? v) (for-all (%one-of (%confirmations)) v)))
  "Actions done without asking, values of git-mode:confirmation.")

(options:define-option %refresher #f (lambda (v) (or (not v) (procedure? v)))
  "The procedure of a Git buffer that rebuilds it, set locally.")

(options:define-option side (lambda (section view) #f) procedure?
  "A procedure of a section and a view that returns what the section's changes are: unstaged, staged, untracked, committed or #f for a section that holds no change; each Git buffer sets it locally.")

(options:define-option %prefix "git" string? "The prefix of a Git buffer's name, set locally.")

(options:define-option locked? #f boolean?
  "Whether a Git buffer keeps what it shows, so a command that would show something else in a buffer of its mode makes another; set locally.")

(options:define-option files '() (lambda (v) (and (list? v) (for-all string? v)))
  "The files a Git buffer is limited to, '() for none; set locally.")

(hooks:define-hook repository-visitors
  "Called with a repository when git-mode:visit-file visits a row that is the root of another repository, such as a submodule's; the first entry, by depth, that returns a buffer has shown it. With none, the folder is visited as files:visit visits it.")

(hooks:define-hook before-refresh "Called with the repository before each refresh.")

(hooks:define-hook visitors
  "Procedures of a git-mode:diff-side and whether to show in another view, which show that version of the file and return its buffer, or return #f; git-mode:visit-file calls them, by depth, before it visits the working tree's file.")

(define-record-type (%diff-side %make-diff-side diff-side?)
  (sealed #t)
  (fields revision path line column))

(define (diff-side revision path line column)
  (unless (string? revision) (assertion-violation 'git-mode:diff-side "not a string" revision))
  (unless (string? path) (assertion-violation 'git-mode:diff-side "not a string" path))
  (unless (and (fixnum? line) (fx> line 0)) (assertion-violation 'git-mode:diff-side "not a line number" line))
  (unless (and (fixnum? column) (fx>= column 0)) (assertion-violation 'git-mode:diff-side "not a column" column))
  (%make-diff-side revision path line column))

(define (diff-side-revision s) (unless (diff-side? s) (assertion-violation 'git-mode:diff-side-revision "not a diff side" s)) (%diff-side-revision s))
(define (diff-side-path s) (unless (diff-side? s) (assertion-violation 'git-mode:diff-side-path "not a diff side" s)) (%diff-side-path s))
(define (diff-side-line s) (unless (diff-side? s) (assertion-violation 'git-mode:diff-side-line "not a diff side" s)) (%diff-side-line s))
(define (diff-side-column s) (unless (diff-side? s) (assertion-violation 'git-mode:diff-side-column "not a diff side" s)) (%diff-side-column s))

(hooks:define-hook after-refresh "Called with the repository after each refresh.")

(tables:define-table keymap "Keys in every Git buffer.")

(tables:define-table status-modes
  "Modes, as keys, of a repository's status buffers, which git-mode:refresh refreshes beside the current Git buffer.")

(hooks:define-hook mode-hook "Called in each buffer that turns on git-mode:mode.")

(modes:define-major-mode mode
  (parent ui:section-mode)
  (lighter "Git")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(tables:define-table commands-keymap "Keys in the command log.")

(hooks:define-hook commands-mode-hook "Called in each command log as its mode is set.")

(modes:define-major-mode commands-mode
  (parent mode)
  (lighter "Git commands")
  (keymap commands-keymap)
  (hook commands-mode-hook)
  (plugin-only #t))

(buffers:define-layer %read-only (read-only) (sticky both))

(buffers:define-kind %contents (content nodes))

(define (%root repository) (git:repository-root repository))

(define (%repository-of b)
  (and (buffers:live? b) (buffers:with-buffer b (repository))))

(define (%git-buffer? b)
  (and (buffers:live? b) (modes:derived? (modes:major-mode b) mode) (%repository-of b) #t))

(define (%buffers-of repository)
  (filter (lambda (b) (and (%git-buffer? b) (string=? (%root (%repository-of b)) (%root repository))))
          (buffers:all)))

(define (%git-buffer-directory b)
  (and (%git-buffer? b) (%root (%repository-of b))))

(define (repository-buffers repository)
  (unless (git:repository? repository)
    (assertion-violation 'git-mode:repository-buffers "not a repository" repository))
  (%buffers-of repository))

(define (%check-task who)
  (unless (current-task)
    (assertion-violation who "not in a task")))

;; A Git buffer's text is the repository's state, so only a refresh
;; writes it.
(define (protect! buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'git-mode:protect! "not a buffer" buffer))
  (let ([n (document:length (buffers:document buffer))])
    (buffers:set-spans! (buffers:layer buffer %read-only) 0 n (list (list 0 n '())))))

(define buffer
  (case-lambda
    [(repo prefix major-mode rebuild)
     (%check-buffer-arguments 'git-mode:buffer repo prefix major-mode rebuild)
     (or (unlocked-buffer repo major-mode) (%make-buffer repo prefix major-mode rebuild))]
    [(repo prefix major-mode rebuild locked-value)
     (%check-buffer-arguments 'git-mode:buffer repo prefix major-mode rebuild)
     (or (%locked-to repo major-mode locked-value)
         (let ([b (%make-buffer repo prefix major-mode rebuild)])
           (%set-local! b locked? #t value locked-value)
           b))]))

(define (%check-buffer-arguments who repo prefix major-mode rebuild)
  (unless (git:repository? repo)
    (assertion-violation who "not a repository" repo))
  (unless (string? prefix)
    (assertion-violation who "not a string" prefix))
  (unless (and (symbol? major-mode) (modes:derived? major-mode mode))
    (assertion-violation who "not a mode derived from git-mode:mode" major-mode))
  (unless (procedure? rebuild)
    (assertion-violation who "not a procedure" rebuild)))

(define (%make-buffer repo prefix major-mode rebuild)
  (let* ([name (%name repo prefix #f #f)]
         [b (buffers:make name (%contents '()))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode major-mode b)
    ;; As git-mode, so the user's own local values still beat these. Lines
    ;; do not wrap, as in Magit, so a commit row stays one line and its
    ;; graph meets the next row's.
    (buffers:with-buffer b
      (call-as-owner %self
        (lambda ()
          (options:set-local! repository repo %refresher rebuild %prefix prefix buffers:revert-function refresh
                             files:offer-save? #f views:wrap-lines #f))))
    b))

(define (%name repository prefix value self)
  (let loop ([n 1])
    (let* ([name (string-append "*" prefix ": " (git:repository-name repository)
                                (if (= n 1) "" (string-append "<" (number->string n) ">")) "*"
                                (if value (string-append "<" value ">") ""))]
           [holder (buffers:find name)])
      (if (and holder (not (eq? holder self)))
          (loop (+ n 1))
          name))))

(define buffer-name
  (case-lambda
    [(buffer) (buffer-name buffer #f)]
    [(buffer value)
     (unless (%git-buffer? buffer)
       (assertion-violation 'git-mode:buffer-name "not a Git buffer" buffer))
     (unless (or (not value) (string? value))
       (assertion-violation 'git-mode:buffer-name "not a string or #f" value))
     (buffers:with-buffer buffer (%name (repository) (%prefix) value buffer))]))

(define (unlocked-buffer repository major-mode)
  (unless (git:repository? repository)
    (assertion-violation 'git-mode:unlocked-buffer "not a repository" repository))
  (find (lambda (b) (and (eq? (modes:major-mode b) major-mode) (not (buffers:with-buffer b (locked?))))) (%buffers-of repository)))

;; A file git asks to edit, such as COMMIT_EDITMSG, is in the git folder,
;; where git finds no work tree; its repository is the folder holding it.
(define (find-current-repository)
  (or (let ([b (buffers:current)]) (and b (%repository-of b)))
      (let ([folder (files:directory)])
        (and folder
             (or (git:find-repository folder)
                 (let ([at (%git-folder-at folder)])
                   (and at (git:find-repository (substring folder 0 at)))))))))

(define (current-repository)
  (or (find-current-repository)
      (error 'git-mode:current-repository "Not inside a Git repository")))

(define (%git-folder-at folder)
  (let loop ([i 0])
    (cond
      [(fx> (fx+ i 6) (string-length folder)) #f]
      [(string=? (substring folder i (fx+ i 6)) "/.git/") (fx+ i 1)]
      [else (loop (fx+ i 1))])))

;; Each repository's Git buffers are stale from the moment one of its
;; commands is queued until the refresh after the last queued one ends;
;; a stale repository holds the tasks waiting for it to be current.
(define %stale (make-hashtable string-hash string=?))

(define (%stale? repository) (hashtable-contains? %stale (%root repository)))

(define (%mark-stale! repository)
  (unless (%stale? repository)
    (hashtable-set! %stale (%root repository) '())))

(define (%mark-current! repository)
  (let ([waiters (hashtable-ref %stale (%root repository) '())])
    (hashtable-delete! %stale (%root repository))
    (for-each (lambda (w) ((cdr w) void)) (list-sort (lambda (a b) (< (car a) (car b))) waiters))))

;; A task waits in the order it first waited: a command that ran git and
;; waits again to put point back goes before a later key's command, which
;; must act on the buffer that command left.
(define %tickets (make-weak-eq-hashtable))

(define %last-ticket 0)

(define (%ticket task)
  (or (eq-hashtable-ref %tickets task #f)
      (begin
        (set! %last-ticket (+ %last-ticket 1))
        (eq-hashtable-set! %tickets task %last-ticket)
        %last-ticket)))

(define (wait-until-current b)
  (unless (buffers:buffer? b)
    (assertion-violation 'git-mode:wait-until-current "not a buffer" b))
  (let ([r (%repository-of b)] [ticket (and (current-task) (%ticket (current-task)))])
    ;; A task's own hold keeps the buffer stale, so it would wait for
    ;; itself.
    (when (and r (current-task))
      (%release! r (current-task)))
    ;; A task resumed before this one may have queued a command, so the
    ;; repository is checked again after each wait.
    (let loop ()
      (when (and r (%stale? r))
        (%check-task 'git-mode:wait-until-current)
        (suspend
          (lambda (resume)
            (hashtable-update! %stale (%root r) (lambda (ws) (cons (cons ticket resume) ws)) '())))
        (loop)))))

(define %ref-facts (make-weak-eq-hashtable))

(define-record-type %refreshing
  (sealed #t)
  (fields (mutable again?) (mutable waiters)))

(define %refreshes (make-weak-eq-hashtable))

(define (%rebuild! b)
  (let ([refresh (buffers:with-buffer b (%refresher))])
    (eq-hashtable-delete! %ref-facts b)
    (when refresh
      (buffers:with-silent-edits b (refresh b))
      (protect! b))))

(define (%refresh-buffer! b)
  (let ([running (eq-hashtable-ref %refreshes b #f)])
    (if running
        (begin
          (%refreshing-again?-set! running #t)
          (suspend (lambda (resume) (%refreshing-waiters-set! running (cons resume (%refreshing-waiters running))))))
        (let ([state (make-%refreshing #f '())])
          (define (done! outcome)
            (eq-hashtable-delete! %refreshes b)
            (for-each (lambda (resume) (resume outcome)) (%refreshing-waiters state)))
          (eq-hashtable-set! %refreshes b state)
          (guard (c [#t (done! (lambda () (raise c))) (raise c)])
            (let loop ()
              (%refreshing-again?-set! state #f)
              (when (buffers:live? b) (%rebuild! b))
              (when (%refreshing-again? state) (loop))))
          (done! void)))))

;; A task's pause leaves its continuation, so dynamic-wind would run the
;; cleanup at every pause; this runs it once, when the body returns or
;; raises.
(define (%finally body cleanup)
  (guard (c [#t (cleanup) (raise c)])
    (call-with-values body
      (lambda results (cleanup) (apply values results)))))

(define (refresh-buffer buffer)
  (unless (%git-buffer? buffer)
    (assertion-violation 'git-mode:refresh-buffer "not a Git buffer" buffer))
  (%check-task 'git-mode:refresh-buffer)
  (%refresh-buffer! buffer))

;; Files git keeps in its own folder, such as a todo list or a message
;; it waits for, are no work of the repository's to save or revert.
(define (%in-repository? repository)
  (let ([root (%root repository)] [git-folder (git:repository-git-folder repository)])
    (lambda (b)
      (let ([path (files:path b)])
        (and path (%path-under? path root) (not (%path-under? path git-folder)))))))

(define (%path-under? path folder)
  (and (fx>= (string-length path) (string-length folder)) (string=? (substring path 0 (string-length folder)) folder)))

(define (%save-repository-buffers! repository)
  (case (save-repository-buffers)
    [(ask) (files:save-some-buffers (%in-repository? repository))]
    [(save) (for-each (lambda (b) (when (and (buffers:modified? b) (files:path b)) (files:save-buffer b)))
                      (filter (%in-repository? repository) (files:buffers)))]
    [else (void)]))

(define (%refresh-buffers! repository buffers)
  (before-refresh repository)
  (%save-repository-buffers! repository)
  ;; A rebuild can fail for its own buffer alone, as a diff whose range
  ;; names a deleted branch does.
  (for-each (lambda (b) (guard (c [(not (cancelled? c)) (report c)]) (%refresh-buffer! b))) buffers)
  (after-refresh repository)
  (when (revert-buffers?)
    (files:revert-changed-buffers (%in-repository? repository)))
  (void))

(define (refresh-repository repository)
  (unless (git:repository? repository)
    (assertion-violation 'git-mode:refresh-repository "not a repository" repository))
  (%check-task 'git-mode:refresh-repository)
  (%refresh-buffers! repository (%buffers-of repository)))

(define (%status-buffers-of repository)
  (filter (lambda (b) (tables:ref status-modes (modes:major-mode b) #f)) (%buffers-of repository)))

(commands:define-command (refresh)
  "Refreshes the current Git buffer and its repository's status buffer."
  (let* ([b (buffers:current)] [r (and b (%repository-of b))])
    (unless r
      (error 'git-mode:refresh "Not a Git buffer"))
    (%refresh-buffers! r (cons b (remq b (%status-buffers-of r))))))

(commands:define-command (refresh-all)
  "Refreshes every Git buffer of the repository."
  (refresh-repository (current-repository)))

(define (%check-confirmation who action question)
  (unless (memq action (enum-set->list (enum-set-universe (%confirmations))))
    (assertion-violation who "not a git-mode:confirmation" action))
  (unless (string? question)
    (assertion-violation who "not a string" question)))

(define (confirmed? action question)
  (%check-confirmation 'git-mode:confirmed? action question)
  (or (and (memq action (no-confirm)) #t) (ask:y-or-n? question)))

(define (confirm action question)
  (%check-confirmation 'git-mode:confirm action question)
  (unless (confirmed? action question)
    (error 'git-mode:confirm "Abort")))

;; A background command says when it ends, as Magit's asynchronous ones
;; do; a command a caller waits for tells the caller.
(define %background (make-weak-eq-hashtable))

;; Every command goes through one wrapper, which serves each request it
;; makes, an edit or a question. Its requests close when it ends, as a
;; stopped command's output, which would end them, is no longer read;
;; one the user refused marks the command canceled before on-end, so its
;; failure says no Git error.
(define (%requests-ended requests on-end)
  (lambda (command)
    (program-requests:program-ended! requests)
    (when (program-requests:canceled? requests) (git:set-command-canceled! command))
    (on-end command)))

(define (%requests-options environment)
  (processes:options [environment (append environment (program-requests:environment) (askpass:environment))]))

(define (%check-start who on-end environment)
  (unless (procedure? on-end)
    (assertion-violation who "not a procedure" on-end))
  (unless (processes:environment? environment)
    (assertion-violation who "not an environment" environment)))

(define (%start-in-background starter on-end environment)
  (let* ([requests (program-requests:output-wrapper)]
         [command (starter (%requests-ended requests on-end) (%requests-options environment) requests)])
    (eq-hashtable-set! %background command #t)
    command))

(define start
  (case-lambda
    [(repository arguments on-end) (start repository arguments on-end '())]
    [(repository arguments on-end environment)
     (%check-start 'git-mode:start on-end environment)
     (%start-in-background (lambda (on-end options wrapper) (git:start repository arguments on-end options wrapper))
                           on-end environment)]))

(define start-line
  (case-lambda
    [(repository line folder shell on-end) (start-line repository line folder shell on-end '())]
    [(repository line folder shell on-end environment)
     (%check-start 'git-mode:start-line on-end environment)
     (%start-in-background (lambda (on-end options wrapper) (git:start-line repository line folder shell on-end options wrapper))
                           on-end environment)]))

(define (run repository arguments)
  (let ([requests (program-requests:output-wrapper)])
    (git:run repository arguments #f (%requests-options '()) requests (%requests-ended requests (lambda (command) (void))))))

(define (ls-remote repository remote patterns)
  (let ([requests (program-requests:output-wrapper)])
    (git:ls-remote repository remote patterns (%requests-options '()) requests (%requests-ended requests (lambda (command) (void))))))

;; A clone has no repository whose buffers could show its error until it
;; succeeds, so its end is said here.
(define (clone url folder arguments on-end)
  (unless (procedure? on-end)
    (assertion-violation 'git-mode:clone "not a procedure" on-end))
  (let ([requests (program-requests:output-wrapper)])
    (git:clone url folder arguments
               (%requests-ended requests
                 (lambda (command)
                   (cond
                     [(git:command-canceled? command) (void)]
                     [(eqv? (git:command-exit command) 0) (ask:message "Git finished")]
                     [else (ask:message (string-append "Git error: " (%summary command)))])
                   (on-end command)))
               (processes:options [directory (or (files:directory) "/")]
                                  [environment (append (program-requests:environment) (askpass:environment))])
               requests)))

;; A failure the caller handles, as of a step Magit tries before another,
;; is logged as every command is, but says no Git error and leaves the
;; error header, as a refusal does; it is no refusal, so the command is
;; not marked canceled.
(define %handled (make-weak-eq-hashtable))

(define (handle-failure! command)
  (unless (git:command? command)
    (assertion-violation 'git-mode:handle-failure! "not a command" command))
  (eq-hashtable-set! %handled command #t))

(define try
  (case-lambda
    [(repository arguments) (try repository arguments #f)]
    [(repository arguments input)
     (unless (git:repository? repository)
       (assertion-violation 'git-mode:try "not a repository" repository))
     (let* ([requests (program-requests:output-wrapper)] [ran #f]
            [on-end (%requests-ended requests (lambda (command) (set! ran command) (handle-failure! command)))])
       (guard (c [(and (git:failed-condition? c) (eq? (git:failure-command c) ran))
                  (values (git:command-exit ran) (git:command-output ran))])
         (git:run repository arguments input (%requests-options '()) requests on-end)
         (values 0 (git:command-output ran))))]))

(define %last-errors (make-hashtable string-hash string=?))

(define (last-error repository)
  (unless (git:repository? repository)
    (assertion-violation 'git-mode:last-error "not a repository" repository))
  (hashtable-ref %last-errors (%root repository) #f))

(define (%summary command)
  (let ([lines (let loop ([s (git:command-output command)] [start 0] [i 0] [acc '()])
                 (cond
                   [(fx= i (string-length s)) (reverse (if (fx< start i) (cons (substring s start i) acc) acc))]
                   [(char=? (string-ref s i) #\newline) (loop s (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
                   [else (loop s start (fx+ i 1) acc)]))])
    (define (trimmed l)
      (let loop ([l l])
        (if (and (fx> (string-length l) 0) (char-whitespace? (string-ref l 0))) (loop (substring l 1 (string-length l))) l)))
    (define (starts? l p) (and (fx>= (string-length l) (string-length p)) (string=? (substring l 0 (string-length p)) p)))
    (let* ([ls (filter (lambda (l) (not (string=? (trimmed l) ""))) lines)]
           [marked (filter (lambda (l) (or (starts? l "fatal:") (starts? l "error:"))) ls)])
      (cond
        [(pair? marked) (trimmed (let ([l (car (reverse marked))]) (substring l 6 (string-length l))))]
        [(pair? ls) (trimmed (car (reverse ls)))]
        [else "git failed"]))))

(define (%command-ended repository command)
  (let ([exit (git:command-exit command)])
    (cond
      [(git:command-canceled? command) (void)]
      [(and (eq-hashtable-ref %handled command #f) (not (eqv? exit 0))) (void)]
      [(eqv? exit 0)
       (hashtable-delete! %last-errors (%root repository))
       (when (eq-hashtable-ref %background command #f)
         (ask:message "Git finished"))]
      [else
       (let ([summary (%summary command)])
         (hashtable-set! %last-errors (%root repository) summary)
         (ask:message (string-append "Git error: " summary " [Type $ for details]")))])
    (let ([holder (and (not (eq-hashtable-ref %background command #f)) (eq-hashtable-ref %holders command #f))])
      (eq-hashtable-delete! %background command)
      (eq-hashtable-delete! %holders command)
      (if holder (%hold! repository holder) (%settle! repository)))))

;; A refresh between two steps of one piece of work would read the
;; repository while the second changes it, as git status fails on a
;; module git submodule deinit is emptying. So a repository refreshes
;; once the work that ran its steps ends, as Magit refreshes once a
;; command ends, and a background command whose end starts more steps
;; refreshes after them, as Magit's inhibit-refresh on the process.
(define %holders (make-weak-eq-hashtable))

(define %work-depths (make-weak-eq-hashtable))

(define-record-type %holds
  (sealed #t)
  (fields repository (mutable tasks) (mutable watched)))

(define %holds-by-root (make-hashtable string-hash string=?))

(define (%holds-of repository)
  (or (hashtable-ref %holds-by-root (%root repository) #f)
      (let ([h (make-%holds repository '() '())])
        (hashtable-set! %holds-by-root (%root repository) h)
        h)))

(define (%held? repository)
  (let ([h (hashtable-ref %holds-by-root (%root repository) #f)]) (and h (pair? (%holds-tasks h)))))

(define (%in-work? task)
  (or (and (commands:this-command) #t) (fx> (eq-hashtable-ref %work-depths task 0) 0)))

(define (%hold! repository task)
  (cond
    [(eq? (task-state task) 'done) (%settle! repository)]
    [else
     (let ([h (%holds-of repository)])
       (unless (memq task (%holds-tasks h))
         (%holds-tasks-set! h (cons task (%holds-tasks h))))
       (unless (memq task (%holds-watched h))
         (%holds-watched-set! h (cons task (%holds-watched h)))
         (call-as-owner %self
           (lambda ()
             (spawn-task
               (lambda (restore)
                 (join-task task)
                 (%holds-watched-set! h (remq task (%holds-watched h)))
                 (%release! repository task)))))))]))

(define (%release! repository task)
  (let ([h (hashtable-ref %holds-by-root (%root repository) #f)])
    (when (and h (memq task (%holds-tasks h)))
      (%holds-tasks-set! h (remq task (%holds-tasks h)))
      (%settle! repository))))

(define (%release-all! task)
  (vector-for-each
    (lambda (h) (when (memq task (%holds-tasks h)) (%release! (%holds-repository h) task)))
    (hashtable-values %holds-by-root)))

(define (%command-done command)
  (when (current-task) (%release-all! (current-task))))

;; The task holds the repository before the on-end that calls this
;; returns, so the background command's own end, which follows, finds it
;; held.
(define (continue repository thunk)
  (unless (git:repository? repository)
    (assertion-violation 'git-mode:continue "not a repository" repository))
  (unless (procedure? thunk)
    (assertion-violation 'git-mode:continue "not a procedure" thunk))
  (%hold! repository
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (call-with-failures-reported repository thunk))))))
  (void))

(define (%settle! repository)
  (unless (or (git:queued? repository) (%held? repository))
    (call-as-owner %self
      (lambda ()
        (spawn-task
          (lambda (restore)
            (%finally
              ;; A repository whose folder is gone, as a deleted worktree's,
              ;; has nothing to read.
              (lambda () (when (file-directory? (%root repository)) (refresh-repository repository)))
              (lambda ()
                (unless (or (git:queued? repository) (%held? repository))
                  (%mark-current! repository))))))))))

;; A failed command a caller waited for has said Git error already, so
;; the caller stops without raising it again, as Magit's synchronous
;; calls return.
(define (call-with-failures-reported repository thunk)
  (unless (git:repository? repository)
    (assertion-violation 'git-mode:call-with-failures-reported "not a repository" repository))
  (unless (procedure? thunk)
    (assertion-violation 'git-mode:call-with-failures-reported "not a procedure" thunk))
  (%check-task 'git-mode:call-with-failures-reported)
  (let ([task (current-task)])
    (eq-hashtable-update! %work-depths task (lambda (n) (fx+ n 1)) 0)
    (%finally
      (lambda ()
        (guard (c [(and (git:failed-condition? c) (memq (git:failure-command c) (git:commands repository))) (void)])
          (thunk)))
      (lambda ()
        (if (fx= (eq-hashtable-ref %work-depths task 1) 1)
            (eq-hashtable-delete! %work-depths task)
            (eq-hashtable-update! %work-depths task (lambda (n) (fx- n 1)) 1))
        (unless (%in-work? task)
          (%release-all! task))))))

(define %command-ids (make-weak-eq-hashtable))

(define %next-command-id 0)

(define (%command-id command)
  (or (eq-hashtable-ref %command-ids command #f)
      (begin
        (set! %next-command-id (+ %next-command-id 1))
        (eq-hashtable-set! %command-ids command %next-command-id)
        %next-command-id)))

(define (%joined words)
  (fold-left (lambda (acc w) (if (string=? acc "") w (string-append acc " " w))) "" words))

(define (%heading command)
  (let ([exit (git:command-exit command)] [line (git:command-line command)] [folder (git:command-folder command)])
    (string-append
      (let ([s (if exit (number->string exit) "")])
        (string-append (make-string (fxmax 0 (fx- 3 (string-length s))) #\space) s))
      " "
      (if line
          (string-append (if (string=? folder "") "" (string-append folder " ")) line)
          (string-append "git … " (%joined (git:command-arguments command)))))))

(define (%log-sections repository)
         (map (lambda (command)
                (let* ([output (git:command-output command)] [exit (git:command-exit command)])
                  (apply ui:section `((type . command) (value . ,(%command-id command))
                                      (hidden . ,(and exit (eqv? exit 0))))
                         (%heading command)
                         (if (string=? output "") '() (list output)))))
              (git:commands repository)))

(define (%refresh-log! b)
  (buffers:reconcile! b (document:token (buffers:document b) 0) (%log-sections (%repository-of b))))

(define (%make-log! repository)
  (let ([b (buffer repository "git-commands" commands-mode %refresh-log!)])
    (buffers:with-silent-edits b (%refresh-log! b))
    (protect! b)
    b))

(define (%log-buffer repository)
  (find (lambda (b) (modes:derived? (modes:major-mode b) commands-mode)) (%buffers-of repository)))

(define (%command-updated repository command)
  (unless (git:command-exit command)
    (%mark-stale! repository)
    (let ([task (current-task)])
      (when (and task (not (eq-hashtable-contains? %holders command)) (%in-work? task))
        (eq-hashtable-set! %holders command task))))
  (let ([b (%log-buffer repository)])
    (when b
      (buffers:with-silent-edits b (%refresh-log! b))
      (protect! b))))

;; The log is shown from another view, which q goes back to, as
;; magit-mode-quit-window selects the window the log was shown from.
(define %shown-from (make-weak-eq-hashtable))

(commands:define-command (show-commands)
  "Shows the log of the repository's commands in another view and selects it."
  (let ([b (%make-log! (current-repository))] [from (layout:selected-view)])
    (layout:select! (layout:display-buffer b))
    (eq-hashtable-set! %shown-from b from)
    (let ([v (layout:selected-view)] [last (%last-section b)])
      (when (and last (eq? (views:buffer v) b))
        (views:set-point! v (ui:section-heading-start last))))))

(define (%last-section b)
  (let ([doc (buffers:document b)] [last #f])
    (unless (fx= (document:length doc) 0)
      (let ([root (document:token doc 0)])
        (document:for-each-child root (fx+ (document:node-start root) 1) (fx- (document:node-end root) 1)
          (lambda (child at) (when (and (document:node? child) (not (document:atom? child))) (set! last child))))))
    last))

(define (%command-at view)
  (let* ([b (views:buffer view)] [s (ui:section-at view)]
         [s (let up ([s s]) (and s (if (eq? (ui:section-type s) 'command) s (up (ui:section-parent s b)))))]
         [r (%repository-of b)])
    (and s r (find (lambda (c) (eqv? (eq-hashtable-ref %command-ids c #f) (ui:section-value s))) (git:commands r)))))

(commands:define-command (stop-command)
  "Asks to kill the process of the command at point, and stops it."
  (let ([command (%command-at (views:current))])
    (unless command
      (error 'git-mode:stop-command "No command at point"))
    (when (git:command-exit command)
      (error 'git-mode:stop-command "Process isn't running"))
    (confirm (confirmation kill-process) "Kill process?")
    (unless (git:command-exit command)
      (git:stop! command))))

(commands:define-command (quit [kill (commands:prefix-argument)])
  "Quits the view; with C-u also kills the buffer, with C-u C-u every Git buffer of the repository."
  (let* ([b (buffers:current)] [r (and b (%repository-of b))])
    (cond
      [(and (pair? kill) (>= (car kill) 16) r)
       (for-each buffers:kill! (%buffers-of r))]
      [kill (%quit-view! b) (when (buffers:live? b) (buffers:kill! b))]
      [else (%quit-view! b)])))

(define (%quit-view! b)
  (let ([from (eq-hashtable-ref %shown-from b #f)])
    (layout:quit-view)
    (when (and from (memq from (layout:views)))
      (eq-hashtable-delete! %shown-from b)
      (layout:select! from))))

(define (section-side section view)
  (unless (views:view? view)
    (assertion-violation 'git-mode:section-side "not a view" view))
  (buffers:with-buffer (views:buffer view) ((side) section view)))

(define (question prompt default)
  (unless (string? prompt)
    (assertion-violation 'git-mode:question "not a string" prompt))
  (unless (or (not default) (string? default))
    (assertion-violation 'git-mode:question "not a string or #f" default))
  (if default (string-append prompt " (default " default "): ") (string-append prompt ": ")))

(define (question-with-items items question)
  (unless (and (list? items) (for-all string? items))
    (assertion-violation 'git-mode:question-with-items "not a list of strings" items))
  (unless (string? question)
    (assertion-violation 'git-mode:question-with-items "not a string" question))
  (fold-right (lambda (item acc) (string-append item "\n" acc)) (string-append "\n" question) items))

(define (%trimmed s)
  (let* ([n (string-length s)]
         [start (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
         [end (let loop ([i n]) (if (and (fx> i start) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
    (substring s start end)))

;; As Magit's magit-read-string-ns.
(define read-word
  (case-lambda
    [(prompt) (read-word prompt #f)]
    [(prompt default)
     (%check-prompt 'git-mode:read-word prompt)
     (%check-optional-string 'git-mode:read-word default)
     (let* ([typed (ask:line (question prompt default) default)]
            [answer (%trimmed (if (and default (string=? typed "")) default typed))])
       (cond
         [(string=? answer "") (error 'git-mode:read-word "Need non-empty input")]
         [(exists char-whitespace? (string->list answer)) (error 'git-mode:read-word "Input contains whitespace")]
         [else answer]))]))

(define (default-remote repository)
  (unless (git:repository? repository)
    (assertion-violation 'git-mode:default-remote "not a repository" repository))
  (let ([remotes (git:remotes repository)])
    (or (let ([at (value-at-point '(remote))]) (and at (member at remotes) at))
        (let* ([branch (git:status-branch (git:status repository))]
               [remote (and branch (git:config repository (string-append "branch." branch ".remote")))])
          (and remote (member remote remotes) remote)))))

(define (%notes-ref-name ref)
  (if (and (fx> (string-length ref) 11) (string=? (substring ref 0 11) "refs/notes/")) (substring ref 11 (string-length ref)) ref))

;; As Magit's magit-notes-read-ref; git-notes and git-patches both ask
;; it.
(define (read-notes-ref prompt)
  (unless (string? prompt)
    (assertion-violation 'git-mode:read-notes-ref "not a string" prompt))
  (let* ([repository (current-repository)] [names (map %notes-ref-name (git:notes-refs repository))]
         [set (git:config repository "core.notesRef")] [default (and set (%notes-ref-name set))]
         [names (if default (cons default (remove default names)) names)])
    (when (null? names)
      (error 'git-mode:read-notes-ref "Nothing selected"))
    (let ([name (ask:choice (question prompt default) (map (lambda (n) (cons n n)) names))])
      (if (and (fx>= (string-length name) 5) (string=? (substring name 0 5) "refs/")) name (string-append "refs/notes/" name)))))

(define (read-remote prompt)
  (unless (string? prompt)
    (assertion-violation 'git-mode:read-remote "not a string" prompt))
  (let* ([repository (current-repository)] [remotes (git:remotes repository)] [default (default-remote repository)])
    (when (null? remotes)
      (error 'git-mode:read-remote "No remote"))
    (ask:choice (question prompt default)
                (map (lambda (r) (cons r r)) (if default (cons default (remove default remotes)) remotes)))))

;; The questions and their defaults are Magit's magit-read-* readers in
;; magit-git.el, which merge, rebase, cherry-pick, revert and reset share.

(define (%git-line repository arguments)
  (guard (c [(git:failed-condition? c) #f])
    (let ([ls (git:output-lines (git:query repository arguments))])
      (and (pair? ls) (not (string=? (car ls) "")) (car ls)))))

(define (%refnames repository)
  (git:output-lines (git:query repository '("for-each-ref" "--format=%(refname:short)" "refs/heads" "refs/remotes" "refs/tags"))))

(define (%special-refnames repository)
  (cons "HEAD"
        (filter (lambda (f) (let ([n (string-length f)]) (and (fx> n 5) (string=? "_HEAD" (substring f (fx- n 5) n)))))
                (directory-list (git:repository-git-folder repository)))))

(define (%current-branch repository) (git:head-branch repository))

(define (%local-names repository) (map git:branch-name (git:branches repository "refs/heads")))

;; A name git reads as more than one ref, such as a branch and a tag of
;; one name, gets its namespace.
(define (%qualified repository name prefix)
  (if (%git-line repository (list "rev-parse" "--symbolic-full-name" name)) name (string-append prefix name)))

(define (%name-branch repository commit)
  (let ([plain (lambda (name) (and name (not (exists (lambda (c) (memv c '(#\~ #\^))) (string->list name))) name))])
    (or (plain (%git-line repository (list "name-rev" "--name-only" "--no-undefined" "--refs=refs/heads/*" commit)))
        (let ([remote (plain (%git-line repository (list "name-rev" "--name-only" "--no-undefined" "--refs=refs/remotes/*" commit)))])
          (and remote (%without-prefix remote "remotes/"))))))

(define (%section-at-point)
  (let* ([v (views:current)] [b (and v (views:buffer v))])
    (and b (%git-buffer? b) (ui:section-at v))))

(define (%painted-branch-at-point)
  (let* ([v (views:current)] [label (%label-at (buffers:document (views:buffer v)) (views:point v))])
    (and label (%label-value label '(branch)))))

(define (branch-or-commit-at-point)
  (let ([s (%section-at-point)])
    (and s
         (let ([repository (%repository-of (views:buffer (views:current)))] [value (ui:section-value s)])
           (case (ui:section-type s)
             [(branch) (%qualified repository value "heads/")]
             [(commit) (or (%painted-branch-at-point) (%name-branch repository value) value)]
             [(tag) (%qualified repository value "tags/")]
             [(unpushed unpulled) (%git-line repository (list "rev-parse" "--verify" "--abbrev-ref" value))]
             [else #f])))))

(define (%branch-at-point)
  (let ([s (%section-at-point)])
    (and s
         (case (ui:section-type s)
           [(branch) (ui:section-value s)]
           [(commit) (or (%painted-branch-at-point)
                         (%name-branch (%repository-of (views:buffer (views:current))) (ui:section-value s)))]
           [else #f]))))

(define (%commit-at-point)
  (let ([s (%section-at-point)]) (and s (eq? (ui:section-type s) 'commit) (ui:section-value s))))

(define (%read-revision prompt candidates default)
  (let ([answer (ask:line-with-candidates (question prompt default) candidates default)])
    (cond
      [(not (string=? answer "")) answer]
      [default default]
      [else (error 'git-mode "Nothing selected")])))

(define (%check-prompt who prompt)
  (unless (string? prompt)
    (assertion-violation who "not a string" prompt)))

(define (%check-optional-string who v)
  (unless (or (not v) (string? v))
    (assertion-violation who "not a string or #f" v)))

(define read-branch-or-commit
  (case-lambda
    [(prompt) (read-branch-or-commit prompt #f '())]
    [(prompt secondary-default) (read-branch-or-commit prompt secondary-default '())]
    [(prompt secondary-default exclude)
     (%check-prompt 'git-mode:read-branch-or-commit prompt)
     (%check-optional-string 'git-mode:read-branch-or-commit secondary-default)
     (unless (and (list? exclude) (for-all string? exclude))
       (assertion-violation 'git-mode:read-branch-or-commit "not a list of strings" exclude))
     (let* ([repository (current-repository)]
            [branch (let ([b (%branch-at-point)]) (and (not (member b exclude)) b))] [commit (%commit-at-point)]
            [current (let ([c (%current-branch repository)]) (and (not (member c exclude)) c))]
            [choices (remp (lambda (c) (member c exclude)) (append (%refnames repository) (%special-refnames repository)))])
       (%read-revision prompt (if (and commit (not branch)) (cons commit choices) choices)
                       (or branch commit secondary-default current)))]))

(define (%other-default repository exclude secondary-default)
  (let* ([current (%current-branch repository)] [at (branch-or-commit-at-point)]
         [exclude (or exclude current)])
    (values exclude
            (or (and at (not (equal? at exclude))
                     (not (and (not current) (equal? (git:resolve-commit repository at) (git:resolve-commit repository "HEAD"))))
                     at)
                (and current (not (equal? current exclude)) current)
                secondary-default
                (git:previous-branch repository)))))

(define read-other-branch-or-commit
  (case-lambda
    [(prompt) (read-other-branch-or-commit prompt #f #f)]
    [(prompt exclude) (read-other-branch-or-commit prompt exclude #f)]
    [(prompt exclude secondary-default)
     (%check-prompt 'git-mode:read-other-branch-or-commit prompt)
     (%check-optional-string 'git-mode:read-other-branch-or-commit exclude)
     (%check-optional-string 'git-mode:read-other-branch-or-commit secondary-default)
     (let ([repository (current-repository)])
       (let-values ([(exclude default) (%other-default repository exclude secondary-default)])
         (%read-revision prompt (remove exclude (%refnames repository)) default)))]))

(define (%split-commas s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) #\,) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define read-other-branches-or-commits
  (case-lambda
    [(prompt) (read-other-branches-or-commits prompt #f #f)]
    [(prompt exclude) (read-other-branches-or-commits prompt exclude #f)]
    [(prompt exclude secondary-default)
     (%check-prompt 'git-mode:read-other-branches-or-commits prompt)
     (%check-optional-string 'git-mode:read-other-branches-or-commits exclude)
     (%check-optional-string 'git-mode:read-other-branches-or-commits secondary-default)
     (let ([repository (current-repository)])
       (let-values ([(exclude default) (%other-default repository exclude secondary-default)])
         (let ([answers (filter (lambda (s) (not (string=? s "")))
                                (%split-commas (ask:line-with-candidates (question prompt default) (remove exclude (%refnames repository)) default)))])
           (cond
             [(pair? answers) answers]
             [default (list default)]
             [else (error 'git-mode "Nothing selected")]))))]))

(define read-other-local-branch
  (case-lambda
    [(prompt) (read-other-local-branch prompt #f #f)]
    [(prompt exclude) (read-other-local-branch prompt exclude #f)]
    [(prompt exclude secondary-default)
     (%check-prompt 'git-mode:read-other-local-branch prompt)
     (%check-optional-string 'git-mode:read-other-local-branch exclude)
     (%check-optional-string 'git-mode:read-other-local-branch secondary-default)
     (let* ([repository (current-repository)] [current (%current-branch repository)]
            [locals (%local-names repository)]
            [at (let ([b (%branch-at-point)]) (and b (member b locals) b))]
            [exclude (or exclude current)]
            [default (or (and at (not (equal? at exclude)) at)
                         (and current (not (equal? current exclude)) current)
                         secondary-default
                         (git:previous-branch repository))]
            [names (remove exclude locals)])
       (when (null? names)
         (error 'git-mode "Nothing to choose from"))
       (ask:choice (question prompt default)
                   (map (lambda (n) (cons n n)) (if (and default (member default names)) (cons default (remove default names)) names))))]))

(define (value-at-point types)
  (unless (and (list? types) (for-all symbol? types))
    (assertion-violation 'git-mode:value-at-point "not a list of section types" types))
  (let* ([v (views:current)] [b (and v (views:buffer v))])
    (and b (%git-buffer? b)
         (or (let ([label (%label-at (buffers:document b) (views:point v))]) (and label (%label-value label types)))
             (let up ([s (ui:section-at v)])
               (and s (if (memq (ui:section-type s) types) (ui:section-value s) (up (ui:section-parent s b)))))))))

(define (region-values type)
  (unless (symbol? type)
    (assertion-violation 'git-mode:region-values "not a section type" type))
  (let* ([v (views:current)] [selection (and v (views:buffer v) (%git-buffer? (views:buffer v)) (ui:section-selection v))])
    (if (and selection (for-all (lambda (s) (eq? (ui:section-type s) type)) selection))
        (map ui:section-value selection)
        '())))

(ui:define-section-kind file-section)

(ui:define-section-kind change-list-section)

(ui:define-section-kind commit-section)

(ui:define-section-kind range-list-section)

(ui:define-section-kind branch-section)

(ui:define-section-kind tag-section)

(ui:define-section-kind remote-section)

(ui:define-section-kind stash-section)

(ui:define-section-kind stashes-section)

(define (%open-url-at-point)
  (let* ([v (views:current)] [b (and v (views:buffer v))])
    (let-values ([(start end) (if b (browse-url:url-at b (views:point v)) (values #f #f))])
      (and start
           (begin (browse-url:open (document:text (buffers:document b) start end) (web:current-client)) #t)))))

(commands:define-command (visit-thing)
  "RET where no section's keymap gives it a meaning: opens the URL at point, else says There is no thing at point that could be visited."
  (unless (%open-url-at-point)
    (error 'git-mode:visit-thing "There is no thing at point that could be visited")))

(commands:define-command (delete-thing)
  "k where no section's keymap gives it a meaning: says There is no thing at point that could be deleted."
  (error 'git-mode:delete-thing "There is no thing at point that could be deleted"))

(commands:define-command (browse-thing)
  "C-c C-o where no section's keymap gives it a meaning: opens the URL at point, else says There is no thing at point that could be browsed."
  (unless (%open-url-at-point)
    (error 'git-mode:browse-thing "There is no thing at point that could be browsed")))

(commands:define-command (copy-thing)
  "C-c C-w where no section's keymap gives it a meaning: says There is no thing at point that we know how to copy."
  (error 'git-mode:copy-thing "There is no thing at point that we know how to copy"))

(define (%git-view who)
  (let ([v (views:current)])
    (unless (and v (%git-buffer? (views:buffer v)))
      (error who "Not in a Git buffer"))
    v))

(define (%worktree-line repository from file line)
  (let ([later (find (lambda (f) (equal? (diff:file-path-bytes f) (diff:file-path-bytes file))) (git:diff repository from))])
    (if later
        (let loop ([hunks (diff:file-hunks later)] [shift 0])
          (cond
            [(null? hunks) (+ line shift)]
            [(< line (diff:hunk-old-start (car hunks))) (+ line shift)]
            [(< line (+ (diff:hunk-old-start (car hunks)) (diff:hunk-old-count (car hunks))))
             (%new-line (car hunks) line)]
            [else (loop (cdr hunks) (+ shift (- (diff:hunk-new-count (car hunks)) (diff:hunk-old-count (car hunks)))))]))
        line)))

;; A removed line's new line is the one that follows it.
(define (%new-line hunk line)
  (let ([lines (diff:hunk-lines hunk)])
    (let loop ([i 0] [next (diff:hunk-new-start hunk)])
      (if (fx= i (vector-length lines))
          next
          (let-values ([(old new) (diff:line-numbers hunk i)])
            (if (and old (= old line))
                (or new next)
                (loop (fx+ i 1) (if new (+ new 1) next))))))))

(define (%line-of hunk index)
  (let ([lines (diff:hunk-lines hunk)])
    (let loop ([i index])
      (if (fx>= i (vector-length lines))
          (let-values ([(old new) (diff:line-numbers hunk (fx- (vector-length lines) 1))])
            (if new (+ new 1) (diff:hunk-new-start hunk)))
          (let-values ([(old new) (diff:line-numbers hunk i)])
            (or new (loop (fx+ i 1))))))))

(define (%first-changed-line file)
  (let ([hunks (diff:file-hunks file)])
    (if (null? hunks)
        1
        (let* ([hunk (car hunks)] [lines (diff:hunk-lines hunk)])
          (let loop ([i 0])
            (cond
              [(fx= i (vector-length lines)) (diff:hunk-new-start hunk)]
              [(eq? (diff:line-kind (vector-ref lines i)) 'context) (loop (fx+ i 1))]
              [else (%line-of hunk i)]))))))

(define (%later-diff side file-section)
  (case side
    [(staged) '()]
    [(committed) (let ([revision (document:node-attribute file-section 'revision #f)]) (and revision (list revision)))]
    [else #f]))

(define (%staged-changes? repository path)
  (not (eqv? 0 (bytevector-length (git:query repository (list "diff" "--cached" "--name-only" "--" path))))))

;; As Magit's magit-diff-visit--sides: the old and new versions a diff
;; line is in, #f for the working tree. A commit's or a range's file
;; section names them in its revision and old-revision attributes.
(define (%sides repository side file-section path)
  (case side
    [(staged) (values (or (document:node-attribute file-section 'old-revision #f) "HEAD") "{index}")]
    [(unstaged) (values (if (%staged-changes? repository path) "{index}" "HEAD") #f)]
    [(committed)
     (let ([new (document:node-attribute file-section 'revision #f)])
       (values (and new (or (document:node-attribute file-section 'old-revision #f) (string-append new "^"))) new))]
    [else (values #f #f)]))

(define (%visited-side view)
  (let* ([b (views:buffer view)] [repository (%repository-of b)]
         [section (ui:section-at view)] [file-section (and section (diff-sections:file-section-of section b))]
         [side (and file-section (section-side file-section view))])
    (and file-section (memq side '(staged unstaged committed))
         (let-values ([(hunk-section index) (diff-sections:line-at view)])
           (let* ([file (diff-sections:file file-section b)]
                  [numbers (and hunk-section (call-with-values (lambda () (diff:line-numbers (diff-sections:hunk hunk-section) index)) cons))]
                  [removed? (and numbers (not (cdr numbers)))]
                  [path (if removed? (diff:file-old-path file) (ui:section-value file-section))])
             (let-values ([(old new) (%sides repository side file-section path)])
               (let ([revision (if removed? old new)])
                 (and revision
                      (diff-side revision path
                                 (cond
                                   [(not numbers) (%first-changed-line file)]
                                   [removed? (car numbers)]
                                   [else (cdr numbers)])
                                 (if hunk-section
                                     (let* ([doc (buffers:document b)] [p (views:point view)]
                                            [width (bytevector-length (diff:line-prefix (vector-ref (diff:hunk-lines (diff-sections:hunk hunk-section)) index)))])
                                       (fxmax 0 (fx- (document:column doc p (buffers:with-buffer b (views:tab-width))) width)))
                                     0))))))))))

(define (worktree-place view)
  (unless (views:view? view)
    (assertion-violation 'git-mode:worktree-place "not a view" view))
  (let* ([b (views:buffer view)] [repository (%repository-of b)] [root (git:repository-root repository)]
         [section (ui:section-at view)] [file-section (and section (diff-sections:file-section-of section b))]
         [side (and file-section (section-side file-section view))])
    (unless (and file-section side)
      (error 'git-mode:visit-file "There is no thing at point that could be visited"))
    (let ([path (string-append root (ui:section-value file-section))])
      (if (eq? side 'untracked)
          (values path 1 0)
          (let ([file (diff-sections:file file-section b)] [later (%later-diff side file-section)])
            (let-values ([(hunk-section index) (diff-sections:line-at view)])
              (let* ([line (if hunk-section
                               (%line-of (diff-sections:hunk hunk-section) index)
                               (%first-changed-line file))]
                     [line (if later (%worktree-line repository later file line) line)]
                     [column (if hunk-section
                                 (let* ([doc (buffers:document b)] [p (views:point view)]
                                        [width (bytevector-length (diff:line-prefix (vector-ref (diff:hunk-lines (diff-sections:hunk hunk-section)) index)))])
                                   (fxmax 0 (fx- (document:column doc p (buffers:with-buffer b (views:tab-width))) width)))
                                 0)])
                (values path line column))))))))

(define (%with-slash path)
  (if (and (fx> (string-length path) 0) (char=? (string-ref path (fx- (string-length path) 1)) #\/)) path (string-append path "/")))

(define (%visit! view other-view? worktree?)
  (let ([side (and (not worktree?) (%visited-side view))])
    (unless (and side (exists (lambda (entry) (entry side other-view?)) (hooks:entries visitors)))
      (%visit-worktree! view other-view?))))

(define (%visit-worktree! view other-view?)
  (let-values ([(path line column) (worktree-place view)])
    (let ([repository (and (file-directory? path) (git:find-repository path))])
      (unless (and repository (string=? (git:repository-root repository) (%with-slash path))
                   (exists (lambda (entry) (entry repository)) (hooks:entries repository-visitors)))
        (let ([b (files:visit path)])
          (if other-view?
              (layout:select! (layout:display-buffer b layout:display-in-other-view))
              (layout:switch-to-buffer b))
          (let* ([v (layout:selected-view)] [doc (buffers:document b)])
            (when (eq? (views:buffer v) b)
              (let ([last (document:line doc (document:length doc))])
                (views:set-point! v (document:column-position doc (fxmax 1 (fxmin line last)) column
                                      (buffers:with-buffer b (views:tab-width))))))))))))

(commands:define-command (visit-file [other-view (commands:prefix-argument)])
  "Visits the version of the file that point's diff line is in, through git-mode:visitors, else the working tree's file at that line; with C-u, in another view."
  (%visit! (%git-view 'git-mode:visit-file) (and other-view #t) #f))

(commands:define-command (visit-worktree-file [other-view (commands:prefix-argument)])
  "Visits the working tree's file of the section at point, at the line of point's diff line, from a staged or committed diff too."
  (%visit! (%git-view 'git-mode:visit-worktree-file) (and other-view #t) #t))

(transient:define-menu dispatch-menu "Every Git menu and the commands that act on changes."
  (title "Transient and dwim commands"))

(commands:define-command (dispatch)
  "Shows the menu of every Git menu and the commands that act on changes."
  (current-repository)
  (transient:show! dispatch-menu))

(define (show-running view)
  (let* ([b (views:buffer view)] [r (and b (%git-buffer? b) (%repository-of b))] [c (and r (git:running r))])
    (and c (string-append (or (git:command-line c) (%joined (cons "git" (git:command-arguments c)))) "…"))))

(ui:define-segment running (show show-running))

;;; Command lines the user types

(saved:define-saved command-history '() (lambda (v) (and (list? v) (for-all string? v))))

(options:define-option command-folder-in-question? #t boolean?
  "Whether the question of git-mode:run-command and its siblings names the folder the line runs in; with #f it is Async shell command: .")

(transient:define-menu run-menu "Running a git or shell command line the user types." (title "Run"))

(define (%line-folder root?)
  (let ([repository (current-repository)])
    (if root? (%root repository) (or (files:directory) (%root repository)))))

(define (%read-command-line folder initial)
  (ask:line-with-history
    (if (command-folder-in-question?) (string-append "Async shell command in " (files:abbreviated-path folder) ": ") "Async shell command: ")
    initial command-history))

;; With git's editor, as Magit's magit--shell-command, so a commit the
;; line starts opens its message in Tuna.
(define (%run-line! line folder)
  (unless (string? line)
    (assertion-violation 'git-mode:run-command "not a string" line))
  (start-line (current-repository) line folder (runs:shell) (lambda (command) (void)) (with-editor:environment "GIT_EDITOR"))
  (show-commands))

(commands:define-command (run-command [line (%read-command-line (%line-folder (commands:prefix-argument)) "git ")]
                                      [root? (commands:prefix-argument)])
  "Runs LINE, git and its arguments as typed, in the user's shell in the current buffer's folder, or with C-u in the repository's root, and shows the command log."
  (%run-line! line (%line-folder root?)))

(commands:define-command (run-command-in-root [line (%read-command-line (%line-folder #t) "git ")])
  "Runs LINE, git and its arguments as typed, in the user's shell in the repository's root, and shows the command log."
  (%run-line! line (%line-folder #t)))

(commands:define-command (run-shell-command [line (%read-command-line (%line-folder (commands:prefix-argument)) #f)]
                                            [root? (commands:prefix-argument)])
  "Runs LINE in the user's shell in the current buffer's folder, or with C-u in the repository's root, and shows the command log."
  (%run-line! line (%line-folder root?)))

(commands:define-command (run-shell-command-in-root [line (%read-command-line (%line-folder #t) #f)])
  "Runs LINE in the user's shell in the repository's root, and shows the command log."
  (%run-line! line (%line-folder #t)))

(commands:define-command (show-run-menu)
  "Shows the menu of commands that run a typed line."
  (current-repository)
  (transient:show! run-menu))

;;; Shared by Git buffers and menus

(define (show-buffer! b)
  (unless (%git-buffer? b)
    (assertion-violation 'git-mode:show-buffer! "not a Git buffer" b))
  (let ([from (buffers:current)])
    (if (and from (%git-buffer? from))
        (layout:switch-to-buffer b)
        (layout:select! (layout:display-buffer b)))))

(define (read-author question)
  (unless (string? question)
    (assertion-violation 'git-mode:read-author "not a string" question))
  (let* ([out (utf8->string (git:query (current-repository) '("log" "--format=%aN <%aE>")))]
         [authors (let split ([i 0] [start 0] [acc '()])
                    (cond
                      [(fx= i (string-length out)) (reverse acc)]
                      [(char=? (string-ref out i) #\newline)
                       (let ([a (substring out start i)]) (split (fx+ i 1) (fx+ i 1) (if (member a acc) acc (cons a acc))))]
                      [else (split (fx+ i 1) start acc)]))])
    (ask:line-with-candidates question authors)))

;; A menu's files are one argument, "-- " and the files separated by
;; commas, as a valued switch reads one string.
(define (arguments-files arguments)
  (unless (and (list? arguments) (for-all string? arguments))
    (assertion-violation 'git-mode:arguments-files "not a list of strings" arguments))
  (let ([files (find (lambda (a) (and (fx>= (string-length a) 3) (string=? (substring a 0 3) "-- "))) arguments)])
    (values (if files
                (let loop ([s (substring files 3 (string-length files))] [start 0] [i 0])
                  (cond
                    [(fx= i (string-length s)) (if (fx< start i) (list (substring s start i)) '())]
                    [(char=? (string-ref s i) #\,) (if (fx< start i) (cons (substring s start i) (loop s (fx+ i 1) (fx+ i 1))) (loop s (fx+ i 1) (fx+ i 1)))]
                    [else (loop s start (fx+ i 1))]))
                '())
            (remp (lambda (a) (eq? a files)) arguments))))

(define (files-argument files)
  (unless (and (list? files) (for-all string? files))
    (assertion-violation 'git-mode:files-argument "not a list of strings" files))
  (if (null? files)
      '()
      (list (fold-left (lambda (acc f) (if (string=? acc "-- ") (string-append acc f) (string-append acc "," f))) "-- " files))))

;;; History and lock

(options:define-option value #f (lambda (v) #t)
  "What a Git buffer shows, one datum its refresher reads, set locally: a diff's spec, a log's revisions, arguments and files.")

(options:define-option value-name (lambda (v) #f) procedure?
  "A procedure from a Git buffer's value to the text its name ends with while it is locked; set locally.")

(options:define-option %back '() list? "The values a buffer showed before its own, each with the point it was left at, newest first; set locally.")

(options:define-option %forward '() list? "The values a buffer showed after its own, each with its point, nearest first; set locally.")

(options:define-option %before #f (lambda (v) (or (not v) (list? v))) "A buffer's value and histories before its last change; set locally.")

(define %history-size 30)

(define (%set-local! b . arguments)
  (buffers:with-buffer b (call-as-owner %self (lambda () (apply options:set-local! arguments)))))

(define (%point-in b)
  (let ([v (views:current)])
    (if (and v (memq v (views:showing b)))
        (views:point v)
        (or (views:last-point b) 0))))

(define (%put-point! b p)
  (let* ([vs (views:showing b)] [v (views:current)] [p (fxmin p (document:length (buffers:document b)))])
    (cond
      [(and v (memq v vs)) (views:set-point! v p)]
      [(pair? vs) (for-each (lambda (v) (views:set-point! v p)) vs)]
      [else (views:set-last-point! b p)])))

(define (%check-git-buffer who b)
  (unless (%git-buffer? b)
    (assertion-violation who "not a Git buffer" b)))

;; A buffer that showed nothing yet, or shows the same again, records
;; nothing, so a new buffer's first value and a repeated command leave
;; the history as it was.
(define (show-value! b v)
  (%check-git-buffer 'git-mode:show-value! b)
  (%check-task 'git-mode:show-value!)
  (let-values ([(was back forward) (buffers:with-buffer b (values (value) (%back) (%forward)))])
    (%set-local! b %before (list was back forward))
    (when (and was (not (equal? was v)))
      (let ([back (cons (cons was (%point-in b)) back)])
        (%set-local! b %back (if (fx> (length back) %history-size) (list-head back %history-size) back) %forward '())))
    (%set-local! b value v)
    (%refresh-buffer! b)))

;; A buffer's value is set as git-mode's own local value only, as one
;; owner's local value would hide a later one of a lower ranked owner.
(define (set-value! b v)
  (%check-git-buffer 'git-mode:set-value! b)
  (%set-local! b value v))

(define (restore-value! b)
  (%check-git-buffer 'git-mode:restore-value! b)
  (%check-task 'git-mode:restore-value!)
  (let ([before (buffers:with-buffer b (%before))])
    (unless before
      (assertion-violation 'git-mode:restore-value! "the buffer's value was not changed" b))
    (%set-local! b value (car before) %back (cadr before) %forward (caddr before) %before #f)
    (%refresh-buffer! b)))

(define (%step! who back? empty)
  (let ([b (buffers:current)])
    (unless (and b (%git-buffer? b))
      (error who "Not in a Git buffer"))
    (let-values ([(was back forward) (buffers:with-buffer b (values (value) (%back) (%forward)))])
      (let ([items (if back? back forward)])
        (when (null? items)
          (error who empty))
        (let ([here (cons was (%point-in b))] [target (car items)])
          (%set-local! b %before (list was back forward))
          (if back?
              (%set-local! b %back (cdr back) %forward (cons here forward))
              (%set-local! b %forward (cdr forward) %back (cons here back)))
          (%set-local! b value (car target))
          (guard (c [#t (restore-value! b) (raise c)])
            (%refresh-buffer! b))
          (%put-point! b (cdr target)))))))

(commands:define-command (back)
  "Shows what the buffer showed before, with point where it was left."
  (%step! 'git-mode:back #t "No previous entry in buffer's history"))

(commands:define-command (forward)
  "Shows what the buffer showed after this, with point where it was left."
  (%step! 'git-mode:forward #f "No next entry in buffer's history"))

(ui:define-link back-link back)

(ui:define-link forward-link forward)

(buffers:define-kind %history-line)

(define (history-links b)
  (%check-git-buffer 'git-mode:history-links b)
  (let-values ([(back? forward? locked) (buffers:with-buffer b (values (pair? (%back)) (pair? (%forward)) (locked?)))])
    (if (and (not locked) (or back? forward?))
        (list (apply %history-line '()
                     (append (if back? (list (back-link '() "[back]")) '())
                             (if (and back? forward?) '(" ") '())
                             (if forward? (list (forward-link '() "[forward]")) '())
                             '("\n"))))
        '())))

(define (locked-buffer repository major-mode v)
  (unless (git:repository? repository)
    (assertion-violation 'git-mode:locked-buffer "not a repository" repository))
  (%locked-to repository major-mode v))

(define (%locked-to repository major-mode v)
  (find (lambda (o) (and (eq? (modes:major-mode o) major-mode) (buffers:with-buffer o (locked?))
                         (equal? (buffers:with-buffer o (value)) v)))
        (%buffers-of repository)))

(commands:define-command (toggle-lock)
  "Locks the buffer to what it shows, so the next command of its kind makes another buffer; in a locked buffer, unlocks it. When another buffer already shows it so, shows that one and kills this one."
  (let* ([b (buffers:current)] [r (and b (%repository-of b))])
    (unless (and r (%git-buffer? b))
      (error 'git-mode:toggle-lock "Not in a Git buffer"))
    (let-values ([(v locked name-of) (buffers:with-buffer b (values (value) (locked?) (value-name)))])
      (unless v
        (error 'git-mode:toggle-lock "This buffer cannot be locked"))
      (let ([other (if locked (unlocked-buffer r (modes:major-mode b)) (%locked-to r (modes:major-mode b) v))])
        (cond
          [other (layout:switch-to-buffer other) (buffers:kill! b)]
          [else
           (buffers:rename! b (buffer-name b (and (not locked) (name-of v))))
           (%set-local! b locked? (not locked))
           (%refresh-buffer! b)])))))

(define (%draw-face-span node view)
  (haml (:span ([data-face (document:node-attribute node 'face)]) (views:draw-children view node))))

(buffers:define-kind %face-span (inline) (draw %draw-face-span))

(define (face-span face . content)
  (unless (or (string? face) (symbol? face))
    (assertion-violation 'git-mode:face-span "not a face's name" face))
  (apply %face-span `((face . ,(if (symbol? face) (symbol->string face) face))) content))

;;; Ref labels

;; One read of the refs serves a buffer's whole refresh: the tasks that
;; build its parts wait for the read the first of them started.
(define (buffer-ref-facts b)
  (%check-git-buffer 'git-mode:buffer-ref-facts b)
  (%check-task 'git-mode:buffer-ref-facts)
  (let ([entry (eq-hashtable-ref %ref-facts b #f)])
    (cond
      [(git:ref-facts? entry) entry]
      [(box? entry) (suspend (lambda (resume) (set-box! entry (cons resume (unbox entry)))))]
      [else
       (let ([waiters (box '())])
         (eq-hashtable-set! %ref-facts b waiters)
         (let ([facts (guard (c [#t (when (eq? (eq-hashtable-ref %ref-facts b #f) waiters) (eq-hashtable-delete! %ref-facts b))
                                    (for-each (lambda (resume) (resume (lambda () (raise c)))) (unbox waiters))
                                    (raise c)])
                        (git:ref-facts (%repository-of b)))])
           (when (eq? (eq-hashtable-ref %ref-facts b #f) waiters)
             (eq-hashtable-set! %ref-facts b facts))
           (for-each (lambda (resume) (resume (lambda () facts))) (unbox waiters))
           facts))])))

(define-enumeration ref-kind (current upstream local remote remote-head tag head other) %ref-kinds)

(define (%ref-face kind)
  (case kind
    [(current) "git-mode.branch-current"]
    [(upstream) "git-mode.branch-upstream"]
    [(local) "git-mode.branch-local"]
    [(remote) "git-mode.branch-remote"]
    [(remote-head) "git-mode.branch-remote-head"]
    [(tag) "git-mode.tag"]
    [(head) "git-mode.head"]
    [else "git-mode.ref-other"]))

(define (%draw-ref-label node view)
  (haml (:span.git-mode-ref-label ([data-face (%ref-face (document:node-attribute node 'kind))]) (views:draw-children view node))))

(define (%draw-push-prefix node view)
  (haml (:span ([data-face "git-mode.branch-remote"]) (views:draw-children view node))))

(buffers:define-kind ref-label (inline) (draw %draw-ref-label))

(buffers:define-kind %push-prefix (inline) (draw %draw-push-prefix))

(define %ref-label-kind (buffers:kind-name (buffers:constructor-kind ref-label)))

(define (%without-prefix s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)
       (substring s (string-length prefix) (string-length s))))

(define (%char-index s c)
  (let scan ([i 0])
    (cond
      [(fx= i (string-length s)) #f]
      [(char=? (string-ref s i) c) i]
      [else (scan (fx+ i 1))])))

(define (%label ref kind . content) (apply ref-label `((ref . ,ref) (kind . ,kind)) content))

;; As Magit's magit-format-ref-labels, from facts read once instead of a
;; git run per label.
(define (ref-labels facts refs)
  (unless (git:ref-facts? facts)
    (assertion-violation 'git-mode:ref-labels "not ref facts" facts))
  (unless (and (list? refs) (for-all string? refs))
    (assertion-violation 'git-mode:ref-labels "not a list of strings" refs))
  (let* ([tag-names (git:ref-facts-tags facts)] [current (git:ref-facts-current facts)]
         [target (and current (git:ref-facts-upstream facts current))]
         [shown (lambda (name) (if (member name tag-names) #f name))])
    (let loop ([refs refs] [state '()] [head '()] [tags '()] [branches '()] [remotes '()] [other '()])
      (if (pair? refs)
          (let ([ref (car refs)])
            (cond
              [(string=? ref "HEAD") (loop (cdr refs) state (list (%label "HEAD" (ref-kind head) "@")) tags branches remotes other)]
              [(%without-prefix ref "refs/tags/")
               => (lambda (name) (loop (cdr refs) state head (cons (%label ref (ref-kind tag) name) tags) branches remotes other))]
              [(%without-prefix ref "refs/heads/") (loop (cdr refs) state head tags (cons ref branches) remotes other)]
              [(%without-prefix ref "refs/remotes/")
               => (lambda (name)
                    (if (let ([slash (%char-index name #\/)])
                          (and slash (string=? (substring name (fx+ slash 1) (string-length name)) "HEAD")))
                        (loop (cdr refs) state head tags branches remotes other)
                        (loop (cdr refs) state head tags branches (cons ref remotes) other)))]
              [(%without-prefix ref "refs/bisect/")
               => (lambda (name) (loop (cdr refs) (list (%label ref (ref-kind other) name)) head tags branches remotes other))]
              [else (loop (cdr refs) state head tags branches remotes (cons (%label ref (ref-kind other) ref) other))]))
          (let ([remotes (reverse remotes)])
            (define (local-name ref) (let ([name (%without-prefix ref "refs/heads/")]) (if (shown name) name (string-append "heads/" name))))
            (define (remote-name ref) (let ([name (%without-prefix ref "refs/remotes/")]) (if (shown name) name (string-append "remotes/" name))))
            (define (remote-label ref kind) (%label ref kind (remote-name ref)))
            (let each ([branches (reverse branches)] [remotes remotes] [head head] [upstream #f] [combined '()])
              (if (pair? branches)
                  (let* ([ref (car branches)] [push (git:ref-facts-push-branch facts ref)]
                         [push (and push (member push remotes) push)]
                         [remotes (if push (remove push remotes) remotes)]
                         [prefix (if push
                                     (let ([name (%without-prefix push "refs/remotes/")])
                                       (list (%push-prefix '() (substring name 0 (fx+ 1 (%char-index name #\/))))))
                                     '())]
                         [label (lambda (kind) (apply %label ref kind (append prefix (list (local-name ref)))))])
                    (cond
                      [(equal? ref current) (each (cdr branches) remotes (list (label (ref-kind current))) upstream combined)]
                      [(equal? ref target) (each (cdr branches) remotes head (label (ref-kind upstream)) combined)]
                      [else (each (cdr branches) remotes head upstream (cons (cons push (label (ref-kind local))) combined))]))
                  (let*-values ([(combined) (reverse combined)]
                                [(upstream remotes combined)
                                 (cond
                                   [(or upstream (not target)) (values upstream remotes combined)]
                                   [(member target remotes) (values (remote-label target (ref-kind upstream)) (remove target remotes) combined)]
                                   [(assoc target combined)
                                    => (lambda (entry)
                                         (values (apply %label (document:node-attribute (cdr entry) 'ref) (ref-kind upstream)
                                                        (cdr (cdr entry)))
                                                 remotes (remq entry combined)))]
                                   [else (values #f remotes combined)])])
                    (append state head (if upstream (list upstream) '()) (reverse tags) (map cdr combined)
                            (map (lambda (r)
                                   (let* ([name (%without-prefix r "refs/remotes/")]
                                          [slash (%char-index name #\/)]
                                          [remote-head (git:ref-facts-symbolic-target facts (string-append "refs/remotes/" (substring name 0 slash) "/HEAD"))])
                                     (remote-label r (if (equal? remote-head r) (ref-kind remote-head) (ref-kind remote)))))
                                 remotes)
                            (reverse other))))))))))

(define (%label-at doc p)
  (let up ([n (and (fx< p (document:length doc)) (document:enclosing doc p))])
    (and n (if (eq? (document:node-kind n) %ref-label-kind) n (up (document:enclosing doc (document:node-start n)))))))

(define (%label-value label types)
  (let ([ref (document:node-attribute label 'ref "")] [kind (document:node-attribute label 'kind #f)])
    (cond
      [(and (memq 'branch types) (memq kind '(current upstream local remote remote-head)))
       (or (%without-prefix ref "refs/heads/") (%without-prefix ref "refs/remotes/"))]
      [(and (memq 'tag types) (eq? kind 'tag)) (%without-prefix ref "refs/tags/")]
      [else #f])))

(define (%for-each-node node proc)
  (unless (document:atom? node)
    (document:for-each-child node (fx+ (document:node-start node) 1) (fx- (document:node-end node) 1)
      (lambda (child at)
        (when (document:node? child)
          (proc child)
          (%for-each-node child proc))))))

(define (%label-stops doc)
  (let ([stops '()])
    (unless (fx= (document:length doc) 0)
      (%for-each-node (document:token doc 0)
        (lambda (n) (when (eq? (document:node-kind n) %ref-label-kind) (set! stops (cons (fx+ (document:node-start n) 1) stops))))))
    (reverse stops)))

(define (%move-to-reference! previous?)
  (let* ([v (%git-view 'git-mode:next-reference)] [p (views:point v)]
         [stops (%label-stops (buffers:document (views:buffer v)))]
         [target (if previous?
                     (let ([before (filter (lambda (s) (fx< s p)) stops)]) (and (pair? before) (car (reverse before))))
                     (find (lambda (s) (fx> s p)) stops))])
    (if target
        (views:set-point! v target)
        (ask:message "No more references"))))

(commands:define-command (next-reference)
  "Moves point to the next ref label in the buffer."
  (%move-to-reference! #f))

(commands:define-command (previous-reference)
  "Moves point to the previous ref label in the buffer."
  (%move-to-reference! #t))

(tables:define-table reference-repeat-keymap "Keys that go on moving between ref labels after C-c C-r.")

;;; The margin

(define-enumeration margin-part (shown author shortstat) margin-parts)

(define-enumeration margin-style (age age-abbreviated date) %margin-styles)

(define-record-type (%margin-settings margin-settings margin-settings?)
  (sealed #t)
  (fields parts style author-width)
  (protocol
    (lambda (new)
      (lambda (parts style author-width)
        (unless (and (enum-set? parts) (enum-set-subset? parts (enum-set-universe (margin-parts))))
          (assertion-violation 'git-mode:margin-settings "not a set of git-mode:margin-parts" parts))
        (unless (memq style (enum-set->list (enum-set-universe (%margin-styles))))
          (assertion-violation 'git-mode:margin-settings "not a git-mode:margin-style" style))
        (unless (and (fixnum? author-width) (fx> author-width 0))
          (assertion-violation 'git-mode:margin-settings "not a positive width" author-width))
        (new parts style author-width)))))

(define (margin-settings-parts s) (%margin-settings-parts (%checked-settings 'git-mode:margin-settings-parts s)))
(define (margin-settings-style s) (%margin-settings-style (%checked-settings 'git-mode:margin-settings-style s)))
(define (margin-settings-author-width s) (%margin-settings-author-width (%checked-settings 'git-mode:margin-settings-author-width s)))

(define (%checked-settings who s)
  (unless (margin-settings? s) (assertion-violation who "not margin settings" s))
  s)

(tables:define-table margins
  "Major modes, as keys, to the git-mode:margin-settings a buffer of that mode starts with; a mode with none has no margin.")

(options:define-option margin-committer-date? #f boolean? "Whether the margin shows the committer date instead of the author date.")

(options:define-option age-units
  '(("Y" "year" "years" 31556952) ("M" "month" "months" 2629746) ("w" "week" "weeks" 604800) ("d" "day" "days" 86400)
    ("h" "hour" "hours" 3600) ("m" "minute" "minutes" 60) ("s" "second" "seconds" 1))
  (lambda (v) (and (list? v) (pair? v)
                   (for-all (lambda (u) (and (list? u) (fx= (length u) 4) (string? (car u)) (string? (cadr u)) (string? (caddr u))
                                             (fixnum? (cadddr u)) (fx> (cadddr u) 0)))
                            v)))
  "The units of a commit's age, longest first: each its letter, singular, plural and length in seconds.")

(options:define-option %margin #f (lambda (v) (or (not v) (margin-settings? v))) "A buffer's own margin settings, set locally.")

(define (%margin-default b)
  (exists (lambda (mode) (tables:ref margins mode #f)) (modes:ancestry (modes:major-mode b))))

(define (%margin-of b) (or (buffers:with-buffer b (%margin)) (%margin-default b)))

(define (age seconds abbreviated?)
  (let ([elapsed (abs (- (time-second (current-time 'time-utc)) seconds))])
    (let loop ([units (age-units)])
      (let* ([u (car units)] [weight (cadddr u)])
        (if (or (null? (cdr units)) (>= (/ elapsed weight) 1))
            (let ([n (exact (round (/ elapsed weight)))])
              (if abbreviated?
                  (string-append (number->string n) (car u))
                  (string-append (number->string n) " " (if (= n 1) (cadr u) (caddr u)))))
            (loop (cdr units)))))))

(define (%two n) (if (< n 10) (string-append "0" (number->string n)) (number->string n)))

(define (date seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (string-append (number->string (date-year d)) "-" (%two (date-month d)) "-" (%two (date-day d)) " "
                   (%two (date-hour d)) ":" (%two (date-minute d)))))

(define (%cut text width)
  (if (fx> (string-length text) width)
      (string-append (substring text 0 (fx- width 1)) "…")
      text))

(define %shortstats (make-weak-eq-hashtable))

(define (%shortstats-of b)
  (or (eq-hashtable-ref %shortstats b #f)
      (let ([t (make-hashtable string-hash string=?)]) (eq-hashtable-set! %shortstats b t) t)))

;; A commit that changes nothing, as a merge may, has no shortstat.
(define (%shortstat-html stat)
  (cond
    [(not stat) "…"]
    [(= (caddr stat) 0) ""]
    [else
     (haml (:span.git-mode-margin-insertions ([data-face "diff.plus"]) (if (= (car stat) 0) "" (format "~a+" (car stat))))
           " "
           (:span.git-mode-margin-deletions ([data-face "diff.minus"]) (if (= (cadr stat) 0) "" (format "~a-" (cadr stat))))
           " "
           (:span.git-mode-margin-files (number->string (caddr stat))))]))

(define (%draw-margin node view)
  (let* ([b (views:buffer view)] [settings (and b (%margin-of b))] [parts (and settings (margin-settings-parts settings))])
    (cond
      [(not (and parts (enum-set-member? 'shown parts))) '()]
      [(enum-set-member? 'shortstat parts)
       (haml (:span.git-mode-margin (%shortstat-html (hashtable-ref (%shortstats-of b) (document:node-attribute node 'name) #f))))]
      [else
       (let ([time (document:node-attribute node 'time 0)])
         (haml (:span.git-mode-margin
                 (when (enum-set-member? 'author parts)
                   (:span.git-mode-margin-author (%cut (document:node-attribute node 'author "") (margin-settings-author-width settings))))
                 (:span.git-mode-margin-date
                   (case (margin-settings-style settings)
                     [(age) (age time #f)]
                     [(age-abbreviated) (age time #t)]
                     [else (date time)])))))])))

(buffers:define-kind %margin-atom (content atom) (draw %draw-margin))

(define %margin-kind (buffers:kind-name (buffers:constructor-kind %margin-atom)))

(define (margin name commit-time author)
  (unless (string? name) (assertion-violation 'git-mode:margin "not a string" name))
  (unless (and (integer? commit-time) (exact? commit-time)) (assertion-violation 'git-mode:margin "not a time in seconds" commit-time))
  (unless (string? author) (assertion-violation 'git-mode:margin "not a string" author))
  (%margin-atom `((name . ,name) (time . ,commit-time) (author . ,author))))

(define (%change-margin! who change)
  (let ([b (buffers:current)])
    (let ([settings (and b (%git-buffer? b) (%margin-of b))])
      (unless settings
        (error who "This buffer has no margin"))
      (%set-local! b %margin (change settings))
      (for-each (lambda (v) (%read-shortstats v b)) (views:showing b)))))

(define (%toggled parts part)
  (if (enum-set-member? part parts)
      (enum-set-difference parts ((enum-set-constructor parts) (list part)))
      (enum-set-union parts ((enum-set-constructor parts) (list part)))))

(commands:define-command (toggle-margin)
  "Shows or hides the buffer's margin."
  (%change-margin! 'git-mode:toggle-margin
    (lambda (s) (margin-settings (%toggled (margin-settings-parts s) 'shown) (margin-settings-style s) (margin-settings-author-width s)))))

(commands:define-command (cycle-margin-style)
  "Cycles the margin's date between an age, an abbreviated age and a date."
  (%change-margin! 'git-mode:cycle-margin-style
    (lambda (s)
      (margin-settings (margin-settings-parts s)
                       (case (margin-settings-style s) [(age) (margin-style age-abbreviated)] [(age-abbreviated) (margin-style date)] [else (margin-style age)])
                       (margin-settings-author-width s)))))

(commands:define-command (toggle-margin-details)
  "Shows or hides the author in the buffer's margin."
  (%change-margin! 'git-mode:toggle-margin-details
    (lambda (s) (margin-settings (%toggled (margin-settings-parts s) 'author) (margin-settings-style s) (margin-settings-author-width s)))))

(commands:define-command (toggle-margin-shortstat)
  "Shows each commit's shortstat in the buffer's margin in place of its author and date, or shows those again."
  (%change-margin! 'git-mode:toggle-margin-shortstat
    (lambda (s) (margin-settings (%toggled (margin-settings-parts s) 'shortstat) (margin-settings-style s) (margin-settings-author-width s)))))

(transient:define-menu margin-menu "What a Git buffer's margin shows.")

(commands:define-command (show-margin-menu)
  "Shows the margin menu."
  (current-repository)
  (transient:show! margin-menu))

(define (%margin-names doc ranges known)
  (let ([names '()])
    (for-each
      (lambda (range)
        (do ([p (car range) (fx+ p 1)]) ((fx>= p (fxmin (cdr range) (document:length doc))))
          (let ([t (document:token doc p)])
            (when (and (document:node? t) (document:atom? t) (eq? (document:node-kind t) %margin-kind))
              (let ([name (document:node-attribute t 'name)])
                (unless (or (hashtable-contains? known name) (member name names))
                  (set! names (cons name names))))))))
      ranges)
    names))

;; Magit runs git once per row at each refresh; the rows drawn are read
;; in one run instead, as they come into view.
(define (%read-shortstats view b)
  (let ([settings (and (%git-buffer? b) (%margin-of b))])
    (when (and settings (enum-set-member? 'shortstat (margin-settings-parts settings)) (enum-set-member? 'shown (margin-settings-parts settings)))
      (let* ([known (%shortstats-of b)] [names (%margin-names (buffers:document b) (views:drawn-ranges view) known)])
        (unless (null? names)
          (for-each (lambda (n) (hashtable-set! known n #f)) names)
          (let ([repository (%repository-of b)])
            (call-as-owner %self
              (lambda ()
                (spawn-task
                  (lambda (restore)
                    (let ([stats (git:shortstats repository names)])
                      (for-each (lambda (n) (hashtable-set! known n (hashtable-ref stats n '(0 0 0)))) names))))))))))))

(keys:bind! keymap "G" refresh-all)
(keys:bind! keymap "q" quit)
(keys:bind! keymap "$" show-commands)
(keys:bind! keymap "?" dispatch)
(keys:bind! keymap "h" dispatch)
(keys:bind! keymap "C-c C-c" dispatch)
(keys:bind! keymap "RET" visit-thing)
(keys:bind! keymap "k" delete-thing)
(keys:bind! keymap "C-c C-o" browse-thing)
(keys:bind! keymap "C-c C-w" copy-thing)
(keys:remap! file-section-keys visit-thing visit-file)
(keys:bind! file-section-keys "C-j" visit-worktree-file)
(keys:bind! file-section-keys "C-RET" visit-worktree-file)
(for-each (lambda (key) (keys:bind! keymap key keys:undefined))
          '("d" "D" "m" "r" "v" "V" "x" "X" "A" "a" "i" "K" "R" "w" "W" "Z" "+"
            "C-w" "M-w" "j" "J"))
(keys:bind! keymap "!" show-run-menu)
(keys:bind! keymap ":" run-command)
(keys:bind! keymap "Q" run-command)
(keys:bind! commands-keymap "k" stop-command)
(keys:bind! commands-keymap "g" keys:undefined)
(keys:bind! keys:global "C-x M-g" dispatch)
(transient:add! dispatch-menu "Essential commands"
  (transient:command "g" "Refresh current buffer" refresh)
  (transient:command "q" "Bury current buffer" quit)
  (transient:command "TAB" "Toggle section at point" ui:section-toggle)
  (transient:command "RET" "Visit thing at point" visit-thing))
(transient:set-group-depth! dispatch-menu "Essential commands" 100)
(transient:add! dispatch-menu #f
  (transient:command "Q" "Command" run-command)
  (transient:command "!" "Run" show-run-menu))
(transient:add! run-menu "Run git subcommand"
  (transient:command "!" "in repository root" run-command-in-root)
  (transient:command "p" "in working directory" run-command))
(transient:add! run-menu "Run shell command"
  (transient:command "s" "in repository root" run-shell-command-in-root)
  (transient:command "S" "in working directory" run-shell-command))
(tables:set! status-line:segments running (status-line:left 60))
(hooks:add! git:command-updated %command-updated)
(hooks:add! git:command-ended %command-ended)
(hooks:add! commands:after-command %command-done)
(hooks:add! files:directory-finders %git-buffer-directory)

(keys:bind! keymap "C-c C-r" next-reference)
(keys:bind! reference-repeat-keymap "n" next-reference)
(keys:bind! reference-repeat-keymap "r" next-reference)
(keys:bind! reference-repeat-keymap "p" previous-reference)
(tables:set! keys:repeat-keymaps reference-repeat-keymap)
(transient:add! margin-menu "Margin"
  (transient:staying-command "L" "Toggle visibility" toggle-margin)
  (transient:staying-command "l" "Cycle style" cycle-margin-style)
  (transient:staying-command "d" "Toggle details" toggle-margin-details))
(hooks:add! views:drawn-ranges-changed %read-shortstats)
(tables:set! web:stylesheets 'git-mode "git-mode/git-mode.css")

#!tuna
(import (git-mode) (git-diff) (git-log) (git) (with-editor) (transient) (modes) (auto-mode) (keys) (commands) (buffers) (document) (views)
        (layout) (files) (faces) (ask) (web) (hooks) (options) (tables) (saved))

(define %self (current-owner))

(define-enumeration committer-date (now keep) %committer-dates)

(define-enumeration staging (verbose ask stage refuse) %stagings)

(define-enumeration style-check (non-empty-second-line overlong-summary-line) %style-checks)

(define (%one-of names) (lambda (v) (and (memq v (enum-set->list (enum-set-universe names))) #t)))

(define (%strings? v) (and (list? v) (for-all string? v)))

(options:define-option arguments '("--verbose") %strings? "The arguments the commit menu starts with.")

(options:define-option published-branches '("origin/master") %strings?
  "The branches whose commits are published; amending one of their commits asks first.")

(options:define-option ask-to-stage (staging verbose) (%one-of (%stagings))
  "What git-commit:create does with nothing staged: verbose asks while showing the unstaged diff, ask asks without it, stage commits everything without asking, refuse raises Nothing staged.")

(options:define-option show-diff #t boolean?
  "Whether a message buffer's opening shows the diff of what will be committed, in another view that is not selected.")

(options:define-option extend-override-date? #t boolean? "Whether extending sets the committer date to now; #f keeps HEAD's.")

(options:define-option reword-override-date? #t boolean? "Whether rewording sets the committer date to now; #f keeps HEAD's.")

(options:define-option major-mode modes:fundamental symbol? "The major mode of message buffers.")

(options:define-option squash-confirm? #t boolean?
  "Whether the fixup and squash commands always pick their target commit in a log, even with a commit at point.")

(options:define-option style-checks (list (style-check non-empty-second-line))
  (lambda (v) (and (list? v) (for-all (%one-of (%style-checks)) v)))
  "The checks made on C-c C-c, values of git-commit:style-check.")

(options:define-option summary-max-length 68 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "The summary length past which characters show in git-commit.overlong-summary.")

(saved:define-saved messages '() %strings?)

(define %history-size 32)

(tables:define-table keymap "Keys in a commit message buffer.")

(hooks:define-hook mode-hook "Called in each message buffer as git-commit:mode turns on.")

(modes:define-minor-mode mode
  "Whether the buffer holds a message git asked for: its history keys, trailers and faces."
  (keymap keymap))

(buffers:define-layer %faces)

(transient:define-menu menu "Making commits."
  (title "Commit")
  (arguments arguments))

(define (date-for option)
  (unless (procedure? option)
    (assertion-violation 'git-commit:date-for "not an option" option))
  (if (eq? (and (option) #t) (not (commands:prefix-argument))) 'now 'keep))

(define (%staged? repository) (pair? (git:diff repository '("--cached"))))

(define (%unstaged? repository) (pair? (git:diff repository '())))

(define (%lines s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (if (fx< start i) (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%head-committer-date repository)
  (let ([out (utf8->string (git:query repository '("log" "-1" "--format=%cD")))])
    (substring out 0 (fxmax 0 (fx- (string-length out) 1)))))

(define (publishing-branches repository commit)
  (unless (git:repository? repository)
    (assertion-violation 'git-commit:publishing-branches "not a repository" repository))
  (unless (string? commit)
    (assertion-violation 'git-commit:publishing-branches "not a string" commit))
  (filter (lambda (b) (guard (c [(git:failed-condition? c) #f]) (git:merged? repository commit b)))
          (published-branches)))

(define (check-published! repository commit action)
  (unless (memq action '(amend-published rebase-published))
    (assertion-violation 'git-commit:check-published! "not amend-published or rebase-published" action))
  (let ([branches (publishing-branches repository commit)])
    (unless (null? branches)
      (let* ([lead (if (eq? action 'amend-published)
                       "This commit has already been published to "
                       "Some of these commits have already been published to ")]
             [tail (if (eq? action 'amend-published) ".\nDo you really want to modify it? " ".\nDo you really want to modify them? ")])
        (git-mode:confirm action
          (if (null? (cdr branches))
              (string-append lead (car branches) tail)
              (git-mode:question-with-items branches (string-append lead (number->string (length branches)) " public branches" tail))))))))

;; As Magit's magit-rebase-interactive-assert, here as Magit's fixup
;; commands call it too. The published question is skipped with DELAY?
;; when every publishing branch is at the first commit, as one may stop
;; there only to add commits after it.
(define %rewrites-confirmed (make-hashtable string-hash string=?))

(define (rewrite-confirmed? repository)
  (unless (git:repository? repository)
    (assertion-violation 'git-commit:rewrite-confirmed? "not a repository" repository))
  (hashtable-ref %rewrites-confirmed (git:repository-root repository) #f))

(define (check-rewrite repository since delay? rebase-merges?)
  (unless (git:repository? repository)
    (assertion-violation 'git-commit:check-rewrite "not a repository" repository))
  (unless (string? since)
    (assertion-violation 'git-commit:check-rewrite "not a string" since))
  (let* ([n (string-length since)]
         [commit (if (and (fx> n 0) (char=? (string-ref since (fx- n 1)) #\^)) (substring since 0 (fx- n 1)) since)]
         [branches (publishing-branches repository commit)]
         [target (git:resolve-commit repository commit)])
    (hashtable-delete! %rewrites-confirmed (git:repository-root repository))
    (when (and (pair? branches)
               (or (not delay?) (not (for-all (lambda (b) (equal? (git:resolve-commit repository b) target)) branches))))
      (check-published! repository commit (git-mode:confirmation rebase-published))
      (hashtable-set! %rewrites-confirmed (git:repository-root repository) #t))
    (if (and (not rebase-merges?)
             (pair? (git:output-lines (git:query repository (list "rev-list" "--merges" (string-append since "..HEAD"))))))
        (case (ask:multiple-choice "Proceed despite merge in rebase range?  "
                (list (ask:option "c" "continue" 'continue) (ask:option "s" "select other" 'select) (ask:option "a" "abort" 'abort)))
          [(continue) since]
          [(select) #f]
          [else (error 'git-commit:check-rewrite "Quit")])
        since)))

(define-record-type %committing
  (sealed #t)
  (fields spec alternative show? (mutable view)))

(define %committing-in (make-hashtable string-hash string=?))

(define (%commit-spec arguments)
  (cond
    [(member "--amend" arguments)
     (if (member "--only" arguments) (git-diff:range-spec "HEAD^..HEAD") (git-diff:staged-spec "HEAD^"))]
    [(or (member "--all" arguments) (member "--allow-empty" arguments)) (git-diff:range-spec "HEAD")]
    [else (git-diff:staged-spec)]))

(define (%alternative-spec arguments)
  (and (member "--amend" arguments) (not (member "--only" arguments)) (git-diff:staged-spec)))

;; A view that already showed the diff before the commit is the user's,
;; so closing leaves it alone.
(define-record-type %shown
  (sealed #t)
  (fields view made? buffer))

(define (%display-diff! repository spec)
  (let* ([before (layout:views)]
         [was (git-mode:unlocked-buffer repository git-diff:mode)]
         [already (and was (pair? (views:showing was)))]
         [b (git-diff:show repository spec (git:diff-arguments))] [v (layout:display-buffer b)])
    (and (not already) (make-%shown v (not (memq v before)) b))))

(define (%close-diff! shown)
  (let ([v (and shown (%shown-view shown))])
    (when (and v (memq v (layout:views)) (eq? (views:buffer v) (%shown-buffer shown)))
      (if (%shown-made? shown)
          (layout:delete-part! (layout:view-node v))
          (views:replace-buffer! v)))))

(define (%show-commit-diff! repository committing spec)
  (ask:message "Diffing changes to be committed (C-g to abort diffing)")
  (let ([shown (%display-diff! repository spec)])
    (when (and shown (not (%committing-view committing)))
      (%committing-view-set! committing shown))))

(define (%close-commit-diff! repository)
  (let ([c (hashtable-ref %committing-in (git:repository-root repository) #f)])
    (hashtable-delete! %committing-in (git:repository-root repository))
    (when c
      (%close-diff! (%committing-view c)))))

(commands:define-command (diff)
  "Shows the diff of what the commit in progress will hold; amending with it shown, the changes the amend adds and all the commit's changes in turn."
  (let* ([repository (git-mode:current-repository)] [c (hashtable-ref %committing-in (git:repository-root repository) #f)])
    (unless c
      (error 'git-commit:diff "No commit in progress"))
    (let* ([shown (git-mode:unlocked-buffer repository git-diff:mode)]
           [shown-spec (and shown (pair? (views:showing shown)) (git-diff:buffer-spec shown))]
           [spec (cond
                   [(not (and shown-spec (equal? shown-spec (%committing-spec c)))) (%committing-spec c)]
                   [(%committing-alternative c) (%committing-alternative c)]
                   [else (error 'git-commit:diff "No alternative diff while committing")])])
      (%show-commit-diff! repository c spec))))

;; A fixup's message buffer shows no diff, as Magit binds
;; magit-commit-show-diff off for it.
(define (%commit! repository arguments environment show?)
  (hashtable-set! %committing-in (git:repository-root repository)
                  (make-%committing (%commit-spec arguments) (%alternative-spec arguments) show? #f))
  (git-mode:start repository (cons "commit" arguments)
    (lambda (command)
      (%close-commit-diff! repository)
      (when (and (not (git:command-canceled? command)) (not (eqv? (git:command-exit command) 0))
                 (let ([out (git:command-output command)])
                   (exists (lambda (l) (string=? l "Aborting commit due to empty commit message.")) (%lines out))))
        (git:set-command-canceled! command)
        (ask:message "Commit canceled")))
    (append (with-editor:environment "GIT_EDITOR") environment))
  (void))

;; A task's pause leaves its continuation, so dynamic-wind would close
;; the view at the question's pause; this closes it once, when the
;; question is answered or refused.
(define (%finally-close shown thunk)
  (guard (c [#t (%close-diff! shown) (raise c)])
    (let ([result (thunk)]) (%close-diff! shown) result)))

(define (%check-strings who arguments)
  (unless (%strings? arguments)
    (assertion-violation who "not a list of strings" arguments)))

;; As Magit's magit-commit-assert.
(define (%commit-assert who repository arguments nopatch? strict?)
  (let ([state (git:sequence-state repository)])
    (cond
      [nopatch? arguments]
      [(or (%staged? repository) (and (member "--all" arguments) (%unstaged? repository))
           (and (not strict?)
                (exists (lambda (a) (or (member a '("--amend" "--allow-empty" "--reset-author" "--signoff"))
                                        (transient:argument-value (list a) "--author=") (transient:argument-value (list a) "--date=")))
                        arguments)))
       arguments]
      [(and state (memq (git:sequence-kind state) (list (git:operation rebase) (git:operation rebase-apply))) (not (%unstaged? repository))
            (ask:y-or-n? "Nothing staged.  Continue in-progress rebase? "))
       (git-mode:start repository '("rebase" "--continue") (lambda (command) (void)) (with-editor:environment "GIT_EDITOR"))
       #f]
      [(file-exists? (string-append (git:repository-git-folder repository) "MERGE_MSG"))
       (cond
         [(git:unmerged? repository) (error who "Unresolved conflicts")]
         [(and (%unstaged? repository) (not (ask:y-or-n? "Proceed with merge despite unstaged changes? ")))
          (error who "Abort")]
         [else arguments])]
      [(not (%unstaged? repository)) (error who "Nothing staged (or unstaged)")]
      [else
       (case (ask-to-stage)
         [(stage) (append arguments '("--all"))]
         [(refuse) (error who "Nothing staged")]
         [(verbose)
          (let ([shown (%display-diff! repository (git-diff:unstaged-spec))])
            (let ([yes? (%finally-close shown (lambda () (ask:y-or-n? "Nothing staged.  Commit all uncommitted changes? ")))])
              (and yes? (append arguments '("--all")))))]
         [else (and (ask:y-or-n? "Nothing staged.  Commit all uncommitted changes? ")
                    (append arguments '("--all")))])])))

(commands:define-command (create [arguments (transient:arguments menu)])
  "Runs git commit with ARGUMENTS, opening the message buffer; with nothing staged, offers to commit everything."
  (%check-strings 'git-commit:create arguments)
  (let* ([repository (git-mode:current-repository)]
         [arguments (%commit-assert 'git-commit:create repository arguments #f #f)])
    (when arguments
      (%commit! repository arguments '() #t))))

(commands:define-command (amend [arguments (transient:arguments menu)])
  "Runs git commit --amend; the message buffer opens with HEAD's message."
  (%check-strings 'git-commit:amend arguments)
  (let ([repository (git-mode:current-repository)])
    (check-published! repository "HEAD" (git-mode:confirmation amend-published))
    (%commit! repository (cons "--amend" arguments) '() #t)))

;; As Magit's magit-commit-squash-internal.
(define (%squash! who repository option commit arguments nopatch? edit? then confirmed?)
  (let ([arguments (%commit-assert who repository arguments nopatch? (not edit?))])
    (when arguments
      (let* ([then (if (and commit then (not (git:merged? repository commit "HEAD")))
                       (case (ask:multiple-choice (string-append commit " isn't an ancestor of HEAD.  ")
                               (list (ask:option "c" "create without rebasing" 'create) (ask:option "s" "select other" 'select)
                                     (ask:option "a" "abort" 'abort)))
                         [(create) #f]
                         [(select) (set! commit #f) then]
                         [else (error who "Quit")])
                       then)]
             [commit (and commit (check-rewrite repository commit #t #f))])
        (if (and commit (or confirmed? (not (or then (commands:prefix-argument) (squash-confirm?)))))
            (let ([arguments (cons* (string-append option commit) (if edit? "--edit" "--no-edit") arguments)])
              (if then
                  (git-mode:call-with-failures-reported repository
                    (lambda ()
                      (git-mode:run repository (cons* "commit" "--no-gpg-sign" (remp (lambda (a) (transient:argument-value (list a) "--gpg-sign=")) arguments)))
                      (then repository commit)))
                  (%commit! repository arguments '() #f))
              #t)
            (let ([shown #f])
              (git-log:select repository
                (string-append "Type C-c C-c on a commit to " (substring option 2 (string-length option)) " into it, or C-c C-k to abort")
                (lambda (picked)
                  (%close-diff! shown)
                  (%squash! who repository option picked arguments nopatch? edit? then #t))
                (lambda () (%close-diff! shown)))
              (when (and (show-diff) (not nopatch?))
                (set! shown (%display-diff! repository (git-diff:staged-spec))))
              #f))))))

(define (fixup-then-rebase option commit arguments rebase)
  (unless (member option '("--fixup=" "--squash=")) (assertion-violation 'git-commit:fixup-then-rebase "not --fixup= or --squash=" option))
  (unless (or (not commit) (string? commit)) (assertion-violation 'git-commit:fixup-then-rebase "not a string or #f" commit))
  (%check-strings 'git-commit:fixup-then-rebase arguments)
  (unless (procedure? rebase) (assertion-violation 'git-commit:fixup-then-rebase "not a procedure" rebase))
  (%squash! 'git-commit:fixup-then-rebase (git-mode:current-repository) option commit arguments #f #f rebase #f)
  (void))

(define (%commit-at-point) (git-mode:value-at-point '(commit)))

(define-syntax define-squash-command
  (syntax-rules ()
    [(_ name who doc option nopatch? edit?)
     (commands:define-command (name [commit (%commit-at-point)] [arguments (transient:arguments menu)])
       doc
       (%check-strings 'who arguments)
       (%squash! 'who (git-mode:current-repository) option commit arguments nopatch? edit? #f #f)
       (void))]))

(define-squash-command fixup git-commit:fixup
  "Makes a fixup commit for COMMIT, git commit --fixup=COMMIT --no-edit, the commit at point or one picked in a log."
  "--fixup=" #f #f)

(define-squash-command squash git-commit:squash
  "Makes a squash commit for COMMIT, git commit --squash=COMMIT --no-edit."
  "--squash=" #f #f)

(define-squash-command alter git-commit:alter
  "Makes an amend! commit for COMMIT, git commit --fixup=amend:COMMIT --edit, its message replacing COMMIT's."
  "--fixup=amend:" #f #t)

(define-squash-command augment git-commit:augment
  "Makes a squash commit for COMMIT, git commit --squash=COMMIT --edit, with a message of its own."
  "--squash=" #f #t)

(define-squash-command revise git-commit:revise
  "Makes a reword! commit for COMMIT, git commit --fixup=reword:COMMIT --edit, changing only its message."
  "--fixup=reword:" #t #t)

(define (%read-reuse-message)
  (let* ([repository (git-mode:current-repository)]
         [default (and (git:resolve-commit repository "ORIG_HEAD") "ORIG_HEAD")]
         [answer (ask:line-with-candidates (git-mode:question "Reuse commit message" default)
                   (git:output-lines (git:query repository '("for-each-ref" "--format=%(refname:short)" "refs/heads" "refs/remotes" "refs/tags")))
                   default)])
    (if (and (string=? answer "") default) default answer)))

(define (%date-environment repository date)
  (unless (memq date '(now keep))
    (assertion-violation 'git-commit "not a git-commit:committer-date" date))
  (if (eq? date 'keep)
      (guard (c [(git:failed-condition? c) '()])
        (list (cons "GIT_COMMITTER_DATE" (%head-committer-date repository))))
      '()))

(commands:define-command (extend [arguments (transient:arguments menu)] [date (date-for extend-override-date?)])
  "Runs git commit --amend --no-edit, adding the staged changes to HEAD; with DATE keep, HEAD's committer date stays."
  (%check-strings 'git-commit:extend arguments)
  (let ([repository (git-mode:current-repository)])
    (check-published! repository "HEAD" (git-mode:confirmation amend-published))
    (git-mode:start repository (append '("commit" "--amend" "--no-edit") arguments) (lambda (command) (void)) (%date-environment repository date))
    (void)))

(commands:define-command (reword [arguments (transient:arguments menu)] [date (date-for reword-override-date?)])
  "Runs git commit --amend --only --allow-empty, changing only HEAD's message, with the committer date DATE says."
  (%check-strings 'git-commit:reword arguments)
  (let ([repository (git-mode:current-repository)])
    (check-published! repository "HEAD" (git-mode:confirmation amend-published))
    (%commit! repository (append '("--amend" "--only" "--allow-empty") arguments) (%date-environment repository date) #t)))

(commands:define-command (show-menu)
  "Shows the commit menu."
  (git-mode:current-repository)
  (transient:show! menu))

(define %message-names
  '("COMMIT_EDITMSG" "MERGE_MSG" "TAG_EDITMSG" "SQUASH_MSG" "EDIT_DESCRIPTION" "NOTES_EDITMSG" "PULLREQ_EDITMSG"
    "MERGEREQ_EDITMSG" "BRANCH_DESCRIPTION"))

(define (%message-file? path)
  (and (string? path)
       (let* ([slash (let loop ([i (fx- (string-length path) 1)]) (cond [(fx< i 0) #f] [(char=? (string-ref path i) #\/) i] [else (loop (fx- i 1))]))]
              [name (if slash (substring path (fx+ slash 1) (string-length path)) path)]
              [folder (if slash (substring path 0 slash) "")])
         (and (member name %message-names)
              (let ([n (string-length folder)])
                (or (and (fx>= n 4) (string=? (substring folder (fx- n 4) n) ".git"))
                    (let loop ([i 0])
                      (and (fx<= (fx+ i 6) n)
                           (or (string=? (substring folder i (fx+ i 6)) "/.git/") (loop (fx+ i 1)))))))
              #t))))

(define (%choose-mode buffer name)
  (and (%message-file? (or (files:path buffer) name)) (major-mode)))

(define (%message-end doc)
  (let ([n (document:length doc)])
    (let loop ([p 0] [line-start? #t])
      (cond
        [(fx>= p n) n]
        [(and line-start? (eqv? (document:token doc p) #\#)) p]
        [else (let ([t (document:token doc p)]) (loop (fx+ p 1) (cond [(eqv? t #\newline) #t] [(char? t) #f] [else line-start?])))]))))

(define (%message-text b)
  (let ([doc (buffers:document b)])
    (%without-final-whitespace (document:text doc 0 (%message-end doc)))))

(define (%push-message! text)
  (unless (or (string=? text "") (and (pair? (messages)) (string=? (car (messages)) text)))
    (let ([all (cons text (messages))])
      (saved:set! messages (if (> (length all) %history-size) (list-head all %history-size) all)))))

(define (%save-message! b) (%push-message! (%message-text b)))

(define (%without-final-whitespace s)
  (if (and (fx> (string-length s) 0) (char-whitespace? (string-ref s (fx- (string-length s) 1))))
      (%without-final-whitespace (substring s 0 (fx- (string-length s) 1)))
      s))

(define (remember-message! message)
  (unless (string? message)
    (assertion-violation 'git-commit:remember-message! "not a string" message))
  (let ([text (%without-final-whitespace message)])
    (%push-message! text)
    (ask:message (if (string=? text "") "No message" "Message saved"))))

(commands:define-command (save-message)
  "Puts the message on git-commit:messages unless it is empty or already the newest."
  (%save-message! (buffers:current)))

(define %history-index (make-weak-eq-hashtable))

(define (%replace-message! b text)
  (let ([end (%message-end (buffers:document b))])
    (buffers:replace! b 1 (fxmax 1 end) (string-append text "\n"))
    (views:set-point! (views:current) 1)))

(define (%step-history! who b n)
  (let* ([index (eq-hashtable-ref %history-index b -1)]
         [_ (when (fx= index -1) (%save-message! b))]
         [index (if (fx= index -1) (if (and (pair? (messages)) (string=? (car (messages)) (%message-text b))) 0 -1) index)]
         [target (+ index n)])
    (cond
      [(null? (messages)) (error who "No previous message")]
      [(>= target (length (messages))) (error who "No previous message")]
      [(< target 0) (error who "No next message")]
      [else
       (eq-hashtable-set! %history-index b target)
       (%replace-message! b (list-ref (messages) target))])))

(commands:define-command (previous-message [n (commands:prefix-number)])
  "Replaces the message with the Nth older one of git-commit:messages, after saving the one there."
  (%step-history! 'git-commit:previous-message (buffers:current) n))

(commands:define-command (next-message [n (commands:prefix-number)])
  "Replaces the message with the Nth newer one of git-commit:messages."
  (%step-history! 'git-commit:next-message (buffers:current) (- n)))

(define %trailer-keys
  '("Signed-off-by" "Acked-by" "Modified-by" "Cc" "Reported-by" "Reviewed-by" "Tested-by" "Suggested-by"))

(define (%user-identity)
  (let-values ([(name email) (git:user (git-mode:current-repository))])
    (string-append (or name "") " <" (or email "") ">")))

(define (%insert-trailer! b key value)
  (let* ([doc (buffers:document b)] [end (%message-end doc)] [text (document:text doc 0 end)]
         [lines (%lines text)]
         [content (let loop ([ls (reverse lines)]) (if (and (pair? ls) (string=? (car ls) "")) (loop (cdr ls)) (reverse ls)))]
         [trailers? (and (pair? content)
                         (let ([last (car (reverse content))])
                           (exists (lambda (k) (let ([p (string-append k ":")])
                                                 (and (fx>= (string-length last) (string-length p))
                                                      (string=? (substring last 0 (string-length p)) p))))
                                   (cons key %trailer-keys))))]
         [kept (apply string-append (map (lambda (l) (string-append l "\n")) content))])
    (buffers:replace! b 1 (fxmax 1 end)
      (string-append kept (if (or trailers? (null? content)) "" "\n") key ": " value "\n"))))

(commands:define-command (insert-trailer [key (ask:line-with-candidates "Trailer: " %trailer-keys)]
                                         [value (ask:line "Value: " (%user-identity))])
  "Inserts the trailer KEY: VALUE at the end of the message."
  (unless (and (string? key) (string? value))
    (assertion-violation 'git-commit:insert-trailer "not a string" (list key value)))
  (%insert-trailer! (buffers:current) key (if (string=? value "") (%user-identity) value)))

(define (%trailer-command key)
  (lambda ()
    (%insert-trailer! (buffers:current) key
      (if (commands:prefix-argument)
          (let* ([name (ask:line "Name: ")] [email (ask:line "Email: ")])
            (string-append name " <" email ">"))
          (%user-identity)))))

(commands:define-command (sign-off) "Inserts a Signed-off-by trailer with the user's name and email; with C-u, reads them." ((%trailer-command "Signed-off-by")))
(commands:define-command (ack) "Inserts an Acked-by trailer." ((%trailer-command "Acked-by")))
(commands:define-command (modified-by) "Inserts a Modified-by trailer." ((%trailer-command "Modified-by")))
(commands:define-command (cc) "Inserts a Cc trailer." ((%trailer-command "Cc")))
(commands:define-command (reported-by) "Inserts a Reported-by trailer." ((%trailer-command "Reported-by")))
(commands:define-command (reviewed-by) "Inserts a Reviewed-by trailer." ((%trailer-command "Reviewed-by")))
(commands:define-command (tested-by) "Inserts a Tested-by trailer." ((%trailer-command "Tested-by")))
(commands:define-command (suggested-by) "Inserts a Suggested-by trailer." ((%trailer-command "Suggested-by")))

(define (check-style b)
  (unless (buffers:buffer? b)
    (assertion-violation 'git-commit:check-style "not a buffer" b))
  (let ([lines (%lines (%message-text b))])
    (and (or (not (memq 'non-empty-second-line (style-checks)))
             (not (and (pair? lines) (pair? (cdr lines)) (not (string=? (cadr lines) ""))))
             (ask:y-or-n? "Second line is not empty.  Commit anyway? "))
         (or (not (memq 'overlong-summary-line (style-checks)))
             (not (and (pair? lines) (> (string-length (car lines)) (summary-max-length))))
             (ask:y-or-n? "Summary line is too long.  Commit anyway? ")))))

(define %scissors-line "# ------------------------ >8 ------------------------")

;; Faces are spans of the buffer's own layer, so they follow each edit,
;; and an edit above the scissors line repaints only the message: the
;; diff --verbose writes below it can be large.
(define (%paint! b to)
  (let* ([doc (buffers:document b)] [n (document:length doc)] [end (%message-end doc)] [spans '()])
    (define (span! a z face) (when (fx< a z) (set! spans (cons (list a z (list (cons 'face face))) spans))))
    (let loop ([p 0] [line 1] [scissors? #f])
      (when (fx< p to)
        (let* ([e (let find ([q p]) (if (or (fx>= q n) (eqv? (document:token doc q) #\newline)) q (find (fx+ q 1))))]
               [text (document:text doc p e)])
          (cond
            [(and (fx> (string-length text) 0) (char=? (string-ref text 0) #\#))
             (span! p e faces:comment)
             (loop (fx+ e 1) (fx+ line 1) (or scissors? (string=? text %scissors-line)))]
            [scissors?
             (cond
               [(and (fx> (string-length text) 0) (char=? (string-ref text 0) #\+)) (span! p e faces:diff.plus)]
               [(and (fx> (string-length text) 0) (char=? (string-ref text 0) #\-)) (span! p e faces:diff.minus)])
             (loop (fx+ e 1) (fx+ line 1) #t)]
            [(fx>= p end) (loop (fx+ e 1) (fx+ line 1) scissors?)]
            [(fx= line 1)
             ;; The first line starts with the root's own token, which is
             ;; no character of the summary.
             (let* ([first (let skip ([q p]) (if (and (fx< q e) (not (char? (document:token doc q)))) (skip (fx+ q 1)) q))]
                    [cut (fxmin e (fx+ first (summary-max-length)))])
               (span! p cut "git-commit.summary")
               (span! cut e "git-commit.overlong-summary"))
             (loop (fx+ e 1) (fx+ line 1) scissors?)]
            [(and (fx= line 2) (fx> (string-length text) 0))
             (span! p e "git-commit.nonempty-second-line")
             (loop (fx+ e 1) (fx+ line 1) scissors?)]
            [else
             (let ([colon (let find ([i 0]) (cond [(fx= i (string-length text)) #f] [(char=? (string-ref text i) #\:) i] [else (find (fx+ i 1))]))])
               (when (and colon (member (substring text 0 colon) %trailer-keys))
                 (span! p (fx+ p colon 1) "git-commit.trailer-key")))
             (loop (fx+ e 1) (fx+ line 1) scissors?)]))))
    (buffers:set-spans! (buffers:layer b %faces) 0 to (reverse spans))))

(define (%mode-on? b) (and (buffers:live? b) (buffers:with-buffer b (mode))))

(define (%after-edit b edit)
  (when (%mode-on? b)
    (let* ([doc (buffers:document b)] [at (%scissors-start doc)]
           [diff (and at (fx- at (string-length %scissors-line)))]
           [edit-end (fx+ (buffers:edit-start edit) (buffers:piece-length (buffers:edit-inserted edit)))])
      (%paint! b (if (and diff (fx<= edit-end diff)) diff (document:length doc))))))

(define (%scissors-start doc)
  (let ([n (document:length doc)] [line %scissors-line])
    (let loop ([p 0])
      (cond
        [(fx> (fx+ p (string-length line)) n) #f]
        [(and (or (fx= p 0) (eqv? (document:token doc (fx- p 1)) #\newline))
              (string=? (document:text doc p (fx+ p (string-length line))) line))
         (fx+ p (string-length line))]
        [else (loop (fx+ p 1))]))))

;; As git-commit-collapse-diff, the diff --verbose writes below the
;; scissors line is folded in each view that shows the buffer.
(define (%fold-diff view)
  (let ([b (views:buffer view)])
    (when (and b (%mode-on? b))
      (let* ([doc (buffers:document b)] [at (%scissors-start doc)] [end (fx- (document:length doc) 1)])
        (when (and at (fx< at end) (null? (views:folds-at view at)))
          (views:fold! view at end))))))

(define (%after-switch view left point) (%fold-diff view))

(define %message-buffers (make-weak-eq-hashtable))

(define (%setup)
  (let* ([b (buffers:current)] [repository (git-mode:find-current-repository)]
         [c (and repository (hashtable-ref %committing-in (git:repository-root repository) #f))])
    (eq-hashtable-set! %message-buffers b #t)
    (when (and c (%committing-show? c) (show-diff))
      (call-as-owner %self
        (lambda () (spawn-task (lambda (restore) (%show-commit-diff! repository c (%committing-spec c)))))))
    (hooks:add-local! with-editor:finish-checks check-style)
    (%paint! b (document:length (buffers:document b)))
    (for-each %fold-diff (views:showing b))
    (ask:message "Type C-c C-c to finish, C-c C-k to cancel, and M-p and M-n to recover older messages")))

(define (%after-visit b)
  (when (%message-file? (files:path b))
    (buffers:with-buffer b
      (options:set-local! mode #t)
      (mode-hook))))

(define (%killed b)
  (when (eq-hashtable-ref %message-buffers b #f)
    (eq-hashtable-delete! %message-buffers b)
    (%save-message! b)))

(define (%canceled path)
  (when (%message-file? path)
    (ask:message "Commit canceled. Message saved")))

(keys:bind! keymap "M-p" previous-message)
(keys:bind! keymap "M-n" next-message)
(keys:bind! keymap "C-c M-s" save-message)
(keys:bind! keymap "C-c C-i" insert-trailer)
(keys:bind! keymap "C-c C-s" sign-off)
(keys:bind! keymap "C-c C-a" ack)
(keys:bind! keymap "C-c C-m" modified-by)
(keys:bind! keymap "C-c C-o" cc)
(keys:bind! keymap "C-c C-p" reported-by)
(keys:bind! keymap "C-c C-r" reviewed-by)
(keys:bind! keymap "C-c C-t" tested-by)
(keys:bind! keymap "C-c M-i" suggested-by)
(keys:bind! keymap "C-c C-d" diff)
(keys:bind! git-diff:keymap "C-c C-d" diff)
(keys:bind! keymap "C-c C-w" keys:undefined)
(transient:add! menu "Arguments"
  (transient:switch "- a" "Stage all modified and deleted files" "--all")
  (transient:switch "- e" "Allow empty commit" "--allow-empty")
  (transient:switch "- v" "Show diff of changes to be committed" "--verbose")
  (transient:switch "- n" "Disable hooks" "--no-verify")
  (transient:switch "- R" "Claim authorship and reset author date" "--reset-author")
  (transient:valued-switch "- A" "Override the author" "--author=" (lambda (question) (git-mode:read-author "Author: ")))
  (transient:valued-switch "- C" "Reuse commit message" "--reuse-message=" (lambda (question) (%read-reuse-message))))
(transient:add! menu "Create"
  (transient:command "c" "Commit" create))
(transient:add! menu "Edit HEAD"
  (transient:command "e" "Extend" extend)
  (transient:command "a" "Amend" amend)
  (transient:command "w" "Reword" reword))
(transient:add! menu "Edit"
  (transient:command "f" "Fixup" fixup)
  (transient:command "s" "Squash" squash)
  (transient:command "A" "Alter" alter)
  (transient:command "n" "Augment" augment)
  (transient:command "W" "Revise" revise))
(transient:add! git-mode:dispatch-menu #f
  (transient:command "c" "Commit" show-menu))
(keys:bind! git-mode:keymap "c" show-menu)
(hooks:add! mode-hook %setup)
(hooks:add! auto-mode:choosers %choose-mode -20)
(hooks:add! files:after-visit %after-visit)
(hooks:add! buffers:after-edit %after-edit)
(hooks:add! buffers:killed %killed)
(hooks:add! with-editor:canceled %canceled)
(hooks:add! layout:after-switch-to-buffer %after-switch)
(tables:set! web:stylesheets 'git-commit "git-commit/git-commit.css")

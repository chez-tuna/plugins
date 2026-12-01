#!tuna
(import (git-mode) (git) (git-branches) (with-editor) (transient) (keys) (commands) (ask) (options))

(define %self (current-owner))

(define (%strings? v) (and (list? v) (for-all string? v)))

(options:define-option push-arguments '() %strings? "The arguments the push menu starts with.")

(options:define-option pull-arguments '() %strings? "The arguments the pull menu starts with.")

;; A menu's descriptions are drawn after every batch and must not wait
;; for git, so they read the branch and its remotes from what a task
;; started with the menu found; the menu shows at once, so the key typed
;; next reaches it.
(define-record-type %branch-state
  (sealed #t)
  (fields branch upstream push-remote remotes remote-branches current-remote))

(define %state #f)

;; A task started for an earlier menu can end after a later menu's, so
;; only the last menu's repository may set the state.
(define %menu-repository #f)

(define (%branch-of repository)
  (or (git:status-branch (git:status repository))
      (error 'git-remotes "No branch is checked out")))

(define (%read-state! repository)
  (let* ([branch (git:status-branch (git:status repository))]
         [state (make-%branch-state branch (and branch (git:upstream repository branch))
                                    (and branch (git:push-remote repository branch))
                                    (git:remotes repository) (git:remote-branches repository) (git:current-remote repository))])
    (when (eq? repository %menu-repository)
      (set! %state state))))

(define (%branch-name) (or (and %state (%branch-state-branch %state)) "HEAD"))

(options:define-option prefer-push-default? #f boolean?
  "Whether pushing to the push remote reads and sets remote.pushDefault rather than branch.BRANCH.pushRemote.")

(options:define-option pull-or-fetch? #f boolean? "Whether the pull menu also offers fetching.")

(define (%push-remote-name) (if (prefer-push-default?) "pushDefault" "pushRemote"))

(define (%push-branch-description creating)
  (let ([remote (and %state (%branch-state-push-remote %state))] [branch (%branch-name)])
    (cond
      [(and remote (member remote (%branch-state-remotes %state)))
       (let ([target (string-append remote "/" branch)])
         (if (member target (%branch-state-remote-branches %state)) target (creating target)))]
      [remote (string-append (%push-remote-name) ", replacing invalid")]
      [else (string-append (%push-remote-name) ", setting that")])))

(define (%push-description) (%push-branch-description (lambda (target) (string-append target ", creating it"))))

(define (%pull-description) (%push-branch-description (lambda (target) (string-append (%push-remote-name) ", replacing non-existent"))))

(define (%upstream-description)
  (or (and %state (%branch-state-upstream %state)) "@{upstream}, creating it"))

(define (%fetch-upstream-description)
  (and %state (%branch-state-current-remote %state)))

(define (%remote-of remote-branch)
  (let loop ([i 0])
    (cond
      [(fx= i (string-length remote-branch)) remote-branch]
      [(char=? (string-ref remote-branch i) #\/) (substring remote-branch 0 i)]
      [else (loop (fx+ i 1))])))

(define (%branch-of-remote-branch remote-branch)
  (let loop ([i 0])
    (cond
      [(fx= i (string-length remote-branch)) remote-branch]
      [(char=? (string-ref remote-branch i) #\/) (substring remote-branch (fx+ i 1) (string-length remote-branch))]
      [else (loop (fx+ i 1))])))

(transient:define-menu push-menu "Pushing the branch."
  (title "Push")
  (arguments push-arguments))

(transient:define-menu pull-menu "Pulling into the branch."
  (title "Pull")
  (arguments pull-arguments))

(transient:define-menu fetch-menu "Fetching from remotes."
  (title "Fetch"))

(define (%check who arguments)
  (unless (%strings? arguments)
    (assertion-violation who "not a list of strings" arguments)))

(define (%read-push-remote repository branch)
  (let* ([remotes (git:remotes repository)]
         [default (or (git:config repository "remote.pushDefault") (and (member "origin" remotes) "origin") (and (pair? remotes) (car remotes)))]
         [answer (ask:line-with-candidates
                   (string-append "Set branch." branch ".pushRemote and push there"
                                  (if default (string-append " (default " default ")") "") ": ")
                   remotes default)]
         [remote (if (and (string=? answer "") default) default answer)])
    (git:set-config! repository (if (prefer-push-default?) "remote.pushDefault" (string-append "branch." branch ".pushRemote")) remote)
    remote))

(define (%push-remote! who repository branch)
  (or (and (not (commands:prefix-argument)) (git:push-remote repository branch))
      (%read-push-remote repository branch)))

(define (%read-upstream repository branch verb)
  (let* ([candidates (git:remote-branches repository)]
         [default (let ([d (string-append "origin/" branch)]) (and (member d candidates) d))]
         [answer (ask:line-with-candidates (string-append "Set upstream of " branch " and " verb " there: ") candidates default)])
    (if (and (string=? answer "") default) default answer)))

(define (%start! repository arguments)
  (git-mode:start repository arguments (lambda (command) (void)))
  (void))

(commands:define-command (push-to-push-remote [arguments (transient:arguments push-menu)])
  "Pushes the branch to the same-named branch of its push-remote, reading and setting the push-remote when it has none or with C-u."
  (%check 'git-remotes:push-to-push-remote arguments)
  (let* ([repository (git-mode:current-repository)] [branch (%branch-of repository)]
         [remote (%push-remote! 'git-remotes:push-to-push-remote repository branch)])
    (%start! repository (append '("push" "-v") arguments
                                (list remote (string-append "refs/heads/" branch ":refs/heads/" branch))))))

(commands:define-command (push-to-upstream [arguments (transient:arguments push-menu)])
  "Pushes the branch to its upstream, reading one and pushing with --set-upstream when it has none or with C-u."
  (%check 'git-remotes:push-to-upstream arguments)
  (let* ([repository (git-mode:current-repository)] [branch (%branch-of repository)]
         [upstream (and (not (commands:prefix-argument)) (git:upstream repository branch))])
    (if upstream
        (%start! repository (append '("push" "-v") arguments
                                    (list (%remote-of upstream) (string-append branch ":refs/heads/" (%branch-of-remote-branch upstream)))))
        (let ([target (%read-upstream repository branch "push")])
          (%start! repository (append '("push" "-v" "--set-upstream") arguments
                                      (list (%remote-of target) (string-append branch ":refs/heads/" (%branch-of-remote-branch target)))))))))

(define (%read-push-target)
  (let* ([repository (git-mode:current-repository)] [branch (%branch-of repository)])
    (ask:line-with-candidates (string-append "Push " branch " to: ") (git:remote-branches repository))))

(define (%read-pull-source)
  (ask:line-with-candidates "Pull from: " (git:remote-branches (git-mode:current-repository))))

(commands:define-command (push-elsewhere [target (%read-push-target)] [arguments (transient:arguments push-menu)])
  "Pushes the branch to the remote branch TARGET."
  (%check 'git-remotes:push-elsewhere arguments)
  (let* ([repository (git-mode:current-repository)] [branch (%branch-of repository)])
    (%start! repository (append '("push" "-v") arguments
                                (list (%remote-of target) (string-append branch ":refs/heads/" (%branch-of-remote-branch target)))))))

(define (%pull! repository arguments remote branch)
  (let* ([rebase? (equal? (git:config repository (string-append "branch." (%branch-of repository) ".rebase")) "true")]
         [arguments (if (and rebase? (not (member "--rebase" arguments))) (append arguments '("--rebase")) arguments)])
    (git-mode:start repository (append '("pull") arguments (list remote (string-append "refs/heads/" branch)))
      (lambda (command) (void))
      (append (with-editor:environment "GIT_EDITOR") '(("GIT_MERGE_AUTOEDIT" . "yes"))))
    (void)))

(commands:define-command (pull-from-push-remote [arguments (transient:arguments pull-menu)])
  "Pulls from the push-remote's same-named branch, setting the push-remote as P p does."
  (%check 'git-remotes:pull-from-push-remote arguments)
  (let* ([repository (git-mode:current-repository)] [branch (%branch-of repository)]
         [remote (%push-remote! 'git-remotes:pull-from-push-remote repository branch)])
    (%pull! repository arguments remote branch)))

(define (%set-upstream! repository branch target)
  (git:run repository (list "branch" (string-append "--set-upstream-to=" target) branch)))

(commands:define-command (pull-from-upstream [arguments (transient:arguments pull-menu)])
  "Pulls from the upstream, reading and setting one when there is none or with C-u."
  (%check 'git-remotes:pull-from-upstream arguments)
  (let* ([repository (git-mode:current-repository)] [branch (%branch-of repository)]
         [upstream (or (and (not (commands:prefix-argument)) (git:upstream repository branch))
                       (let ([target (%read-upstream repository branch "pull from")])
                         (git-mode:call-with-failures-reported repository (lambda () (%set-upstream! repository branch target)))
                         target))])
    (%pull! repository arguments (%remote-of upstream) (%branch-of-remote-branch upstream))))

(commands:define-command (pull-elsewhere [source (%read-pull-source)] [arguments (transient:arguments pull-menu)])
  "Pulls from the remote branch SOURCE."
  (%check 'git-remotes:pull-elsewhere arguments)
  (%pull! (git-mode:current-repository) arguments (%remote-of source) (%branch-of-remote-branch source)))

(commands:define-command (fetch-from-push-remote [arguments (transient:arguments fetch-menu)])
  "Fetches the push-remote, setting it as P p does."
  (%check 'git-remotes:fetch-from-push-remote arguments)
  (let* ([repository (git-mode:current-repository)] [branch (%branch-of repository)])
    (%start! repository (append '("fetch") arguments (list (%push-remote! 'git-remotes:fetch-from-push-remote repository branch))))))

(commands:define-command (fetch-from-upstream [arguments (transient:arguments fetch-menu)])
  "Fetches the current remote, the upstream's, else the only one, else origin, asking nothing."
  (%check 'git-remotes:fetch-from-upstream arguments)
  (let* ([repository (git-mode:current-repository)] [remote (git:current-remote repository)])
    (unless remote
      (error 'git-remotes:fetch-from-upstream "The \"current\" remote could not be determined"))
    (%start! repository (append '("fetch") arguments (list remote)))))

(commands:define-command (fetch-elsewhere [remote (ask:line-with-candidates "Fetch remote: " (git:remotes (git-mode:current-repository)))]
                                          [arguments (transient:arguments fetch-menu)])
  "Fetches REMOTE."
  (%check 'git-remotes:fetch-elsewhere arguments)
  (%start! (git-mode:current-repository) (append '("fetch") arguments (list remote))))

(commands:define-command (fetch-all [arguments (transient:arguments fetch-menu)])
  "Fetches every remote."
  (%check 'git-remotes:fetch-all arguments)
  (%start! (git-mode:current-repository) (append '("fetch" "--all") arguments)))

(define (%choose prompt names default)
  (when (null? names)
    (error 'git-remotes "Nothing to choose from"))
  (ask:choice (git-mode:question prompt default)
              (map (lambda (n) (cons n n)) (if (and default (member default names)) (cons default (filter (lambda (n) (not (equal? n default))) names)) names))))


(define (%remote-if-several prompt)
  (let ([remotes (git:remotes (git-mode:current-repository))])
    (if (and (pair? remotes) (null? (cdr remotes))) (car remotes) (git-mode:read-remote prompt))))

(define (%push-branch repository branch remote-branches)
  (let ([r (git:push-remote repository branch)])
    (and r (let ([t (string-append r "/" branch)]) (and (member t remote-branches) t)))))

;; As Magit's magit-push-other.
(define (%read-push-other)
  (let* ([repository (git-mode:current-repository)]
         [locals (map git:branch-name (git:branches repository "refs/heads"))]
         [at (let ([b (git-mode:value-at-point '(branch))])
               (if b (and (member b locals) b) (git-mode:value-at-point '(commit))))]
         [source (let ([answer (ask:line-with-candidates (git-mode:question "Push" at) (if (and at (not (member at locals))) (cons at locals) locals) at)])
                   (if (and (string=? answer "") at) at answer))]
         [remote-branches (git:remote-branches repository)]
         [current (git:status-branch (git:status repository))]
         [target-default (cond
                           [(member source locals) (or (%push-branch repository source remote-branches) (git:upstream repository source))]
                           [(and current (git:merged? repository source "HEAD"))
                            (or (%push-branch repository current remote-branches) (git:upstream repository current))]
                           [else #f])]
         [candidates (append (filter (lambda (t) (not (member t remote-branches)))
                                     (map (lambda (r) (string-append r "/" source)) (git:remotes repository)))
                             remote-branches)]
         [target (let ([answer (ask:line-with-candidates (git-mode:question (string-append "Push " source " to") target-default) candidates target-default)])
                   (if (and (string=? answer "") target-default) target-default answer))])
    (unless (let ([slash (%remote-of target)]) (and (not (string=? slash target)) (fx< (fx+ (string-length slash) 1) (string-length target))))
      (error 'git-remotes:push-other (string-append "`" target "' doesn't have the form REMOTE/BRANCH")))
    (list source target)))

(commands:define-command (push-other [source+target (%read-push-other)] [arguments (transient:arguments push-menu)])
  "Pushes a branch or commit read to a remote branch read."
  (%check 'git-remotes:push-other arguments)
  (let* ([repository (git-mode:current-repository)] [source (car source+target)] [target (cadr source+target)]
         [tracked? (member target (git:remote-branches repository))])
    (%start! repository (append '("push" "-v") arguments
                                (list (%remote-of target)
                                      (string-append source ":" (if tracked? (%branch-of-remote-branch target)
                                                                    (string-append "refs/heads/" (%branch-of-remote-branch target)))))))))

(define (%trimmed s)
  (let loop ([start 0] [end (string-length s)])
    (cond
      [(and (fx< start end) (memv (string-ref s start) '(#\space #\tab))) (loop (fx+ start 1) end)]
      [(and (fx< start end) (memv (string-ref s (fx- end 1)) '(#\space #\tab))) (loop start (fx- end 1))]
      [else (substring s start end)])))

;; As a comma-separated answer in Emacs, blanks around each comma are
;; part of the separator.
(define (%split-commas s)
  (let loop ([i 0] [start 0] [acc '()])
    (define (with-piece) (let ([piece (%trimmed (substring s start i))]) (if (string=? piece "") acc (cons piece acc))))
    (cond
      [(fx= i (string-length s)) (reverse (with-piece))]
      [(char=? (string-ref s i) #\,) (loop (fx+ i 1) (fx+ i 1) (with-piece))]
      [else (loop (fx+ i 1) start acc)])))

(define (%read-refspecs)
  (let ([remote (git-mode:read-remote "Push to remote")])
    (list remote (%split-commas (ask:line-with-candidates "Push refspec,s: "
                                  (cons "HEAD" (map git:branch-name (git:branches (git-mode:current-repository) "refs/heads"))) #f)))))

(commands:define-command (push-refspecs [remote+refspecs (%read-refspecs)] [arguments (transient:arguments push-menu)])
  "Pushes refspecs read to a remote read."
  (%check 'git-remotes:push-refspecs arguments)
  (%start! (git-mode:current-repository) (append '("push" "-v") arguments (list (car remote+refspecs)) (cadr remote+refspecs))))

(commands:define-command (push-matching [remote (%remote-if-several "Push matching branches to")] [arguments (transient:arguments push-menu)])
  "Pushes every branch that has a branch of its name on REMOTE."
  (%check 'git-remotes:push-matching arguments)
  (%start! (git-mode:current-repository) (append '("push" "-v") arguments (list remote ":"))))

(define (%read-tag)
  (let* ([repository (git-mode:current-repository)] [tags (map git:tag-name (git:tags repository))] [at (git-mode:value-at-point '(tag))]
         [tag (%choose "Push tag" tags at)])
    (list tag (%remote-if-several (string-append "Push " tag " to remote")))))

(commands:define-command (push-tag [tag+remote (%read-tag)] [arguments (transient:arguments push-menu)])
  "Pushes a tag read to a remote."
  (%check 'git-remotes:push-tag arguments)
  (%start! (git-mode:current-repository) (append (list "push" (cadr tag+remote) (car tag+remote)) arguments)))

(commands:define-command (push-tags [remote (%remote-if-several "Push tags to remote")] [arguments (transient:arguments push-menu)])
  "Pushes every tag to REMOTE."
  (%check 'git-remotes:push-tags arguments)
  (%start! (git-mode:current-repository) (append (list "push" remote "--tags") arguments)))

(define (%read-fetch-remote)
  (let ([repository (git-mode:current-repository)])
    (let* ([default (git-mode:default-remote repository)]
           [answer (ask:line-with-candidates (git-mode:question "Fetch from remote or url" default)
                                             (append (git:remotes repository) '("https://" "git://" "git@")) default)])
      (if (and (string=? answer "") default) default answer))))

(define (%read-fetch-branch)
  (let* ([remote (%read-fetch-remote)]
         [branches (map (lambda (b) (%branch-of-remote-branch b))
                        (filter (lambda (b) (string=? (%remote-of b) remote)) (git:remote-branches (git-mode:current-repository))))])
    (list remote (ask:line-with-candidates "Fetch branch: " branches #f))))

(commands:define-command (fetch-branch [remote+branch (%read-fetch-branch)] [arguments (transient:arguments fetch-menu)])
  "Fetches one branch of a remote read."
  (%check 'git-remotes:fetch-branch arguments)
  (%start! (git-mode:current-repository) (append (list "fetch" (car remote+branch) (cadr remote+branch)) arguments)))

;; The remote's refs are read with the channel's wrapper, so a password
;; it needs is asked for.
(define (%read-fetch-refspec)
  (let* ([repository (git-mode:current-repository)] [remote (%read-fetch-remote)])
    (ask:message "Determining available refs...")
    (let ([refs (filter (lambda (ref) (not (let ([n (string-length ref)]) (and (fx>= n 3) (string=? "^{}" (substring ref (fx- n 3) n)))))) (map car (git-mode:ls-remote repository remote '())))])
      (list remote (ask:line-with-candidates "Fetch using refspec: " refs #f)))))

(commands:define-command (fetch-refspec [remote+refspec (%read-fetch-refspec)] [arguments (transient:arguments fetch-menu)])
  "Fetches a refspec read from a remote read."
  (%check 'git-remotes:fetch-refspec arguments)
  (%start! (git-mode:current-repository) (append (list "fetch" (car remote+refspec) (cadr remote+refspec)) arguments)))

(options:define-option show-configuration? #t boolean? "Whether the remote menu shows the remote's variables.")

(define-enumeration push-default (ask-if-unset ask never) %push-defaults)

(options:define-option set-push-default (push-default ask-if-unset)
  (lambda (v) (or (string? v) (and (memq v (enum-set->list (enum-set-universe (%push-defaults)))) #t)))
  "How adding a remote sets remote.pushDefault: a value of git-remotes:push-default, or a remote's name.")

(options:define-option remote-arguments '("-f") %strings? "The arguments the remote menu starts with.")

(transient:define-menu remote-menu "Adding, renaming, removing and pruning remotes, and a remote's settings."
  (title "Remote")
  (arguments remote-arguments))

(transient:define-menu configure-menu "A remote's settings." (title "Configure remote"))

(define-record-type %remote-settings
  (sealed #t)
  (fields remote values))

(define %remote-state #f)

(define %menu-remote #f)

(define (%remote-keys remote)
  (map (lambda (k) (string-append "remote." remote "." k)) '("url" "fetch" "pushurl" "push" "tagOpt" "followRemoteHEAD")))

(define (%read-remote-state! repository remote)
  (let ([values (map (lambda (key) (cons key (git:config-all repository key))) (%remote-keys remote))])
    (when (equal? remote %menu-remote)
      (set! %remote-state (make-%remote-settings remote values)))))

(define (%remote-values key)
  (let ([pair (and %remote-state (assoc (string-append "remote." (%remote-settings-remote %remote-state) "." key) (%remote-settings-values %remote-state)))])
    (if pair (cdr pair) '())))

(define (%remote-name) (or %menu-remote "…"))

(define (%values-description key)
  (lambda ()
    (let ([values (%remote-values key)])
      (string-append "remote." (%remote-name) "." key " " (if (null? values) "unset" (fold-left (lambda (acc v) (if (string=? acc "") v (string-append acc ", " v))) "" values))))))

(define (%reread! repository)
  (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%read-remote-state! repository %menu-remote))))))

(define (%joined values) (fold-left (lambda (acc v) (if (string=? acc "") v (string-append acc ", " v))) "" values))

(define (%read-values key)
  (%split-commas (ask:line (string-append "remote." %menu-remote "." key ": ") (%joined (%remote-values key)))))

;; git remote set-url --delete takes an extended regular expression.
(define (%exact-pattern s)
  (let ([quoted (fold-right (lambda (c acc) (if (memv c (string->list ".[]\\()*+?{}|^$")) (cons* #\\ c acc) (cons c acc))) '() (string->list s))])
    (string-append "^" (list->string quoted) "$")))

(define (%set-urls! key push?)
  (let* ([repository (git-mode:current-repository)] [remote %menu-remote] [old (%remote-values key)] [new (%read-values key)])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (for-each (lambda (u) (unless (member u old) (git:run repository (append '("remote" "set-url") (if push? '("--push") '()) (list "--add" remote u)))))
                  new)
        (for-each (lambda (u) (unless (member u new) (git:run repository (append '("remote" "set-url") (if push? '("--push") '()) (list "--delete" remote (%exact-pattern u))))))
                  old)))
    (%reread! repository)))

(commands:define-command (set-url) "Asks the remote's URLs and sets them." (%set-urls! "url" #f))

(commands:define-command (set-pushurl) "Asks the remote's push URLs and sets them." (%set-urls! "pushurl" #t))

(commands:define-command (set-fetch)
  "Asks the remote's fetch refspecs, separated by commas, and sets them, or unsets them on an empty answer."
  (let* ([repository (git-mode:current-repository)] [key (string-append "remote." %menu-remote ".fetch")] [new (%read-values "fetch")])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (unless (null? (git:config-all repository key))
          (git:run repository (list "config" "--unset-all" key)))
        (for-each (lambda (spec) (git:run repository (list "config" "--add" key spec))) new)))
    (%reread! repository)))

(commands:define-command (set-push)
  "Asks the remote's push refspec and sets it, or unsets it on an empty answer."
  (let* ([repository (git-mode:current-repository)] [key (string-append "remote." %menu-remote ".push")]
         [answer (ask:line (string-append key ": ") #f)])
    (git-mode:call-with-failures-reported repository (lambda () (git:set-config! repository key (if (string=? answer "") #f answer))))
    (%reread! repository)))

(define (%remote-variable key name choices fallback)
  (transient:variable key (lambda () (string-append "remote." (%remote-name) "." name))
                      (lambda () (let ([v (%remote-values name)]) (and (pair? v) (car v))))
                      choices
                      (lambda (value)
                        (let ([repository (git-mode:current-repository)])
                          (git-mode:call-with-failures-reported repository
                            (lambda () (git:set-config! repository (string-append "remote." %menu-remote "." name) value)))
                          (%read-remote-state! repository %menu-remote)))
                      (lambda (question choices) (ask:choice question (map (lambda (c) (cons c c)) choices)))
                      fallback))

(define (%variable-entries)
  (list (transient:staying-command "u" (%values-description "url") set-url)
        (transient:staying-command "U" (%values-description "fetch") set-fetch)
        (transient:staying-command "s" (%values-description "pushurl") set-pushurl)
        (transient:staying-command "S" (%values-description "push") set-push)
        (%remote-variable "O" "tagOpt" '("--no-tags" "--tags") #f)
        (%remote-variable "h" "followRemoteHEAD" '("create" "always" "warn") (lambda () "default:create"))))

;; The menu shows at once, so the key typed next reaches it; a task finds
;; the current remote, when none is given, and reads its settings.
(define (%show-remote! repository m remote)
  (set! %menu-remote remote)
  (set! %remote-state #f)
  (transient:show! m)
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (let ([remote (or remote (git:current-remote repository))])
            (when remote
              (unless %menu-remote (set! %menu-remote remote))
              (%read-remote-state! repository remote))))))))

(commands:define-command (show-remote-menu)
  "Shows the remote menu for the current remote."
  (%show-remote! (git-mode:current-repository) remote-menu #f))

(commands:define-command (configure [remote (git-mode:read-remote "Configure remote")])
  "Shows the configuration menu of REMOTE."
  (%show-remote! (git-mode:current-repository) configure-menu remote))

;; As Magit's magit-remote-add, which suggests a fork: another owner of
;; the same repository name.
(define (%url-like repository name)
  (let* ([origin (git:config repository "remote.origin.url")]
         [last-slash (and origin (let loop ([i (fx- (string-length origin) 1)])
                                   (cond [(fx< i 0) #f] [(char=? (string-ref origin i) #\/) i] [else (loop (fx- i 1))])))])
    (and last-slash (fx< (fx+ last-slash 1) (string-length origin))
         (let ([owner-start (let loop ([i last-slash])
                              (if (and (fx> i 0) (not (memv (string-ref origin (fx- i 1)) '(#\/ #\:)))) (loop (fx- i 1)) i))])
           (and (fx< owner-start last-slash)
                (string-append (substring origin 0 owner-start) name (substring origin last-slash (string-length origin))))))))

(define (%read-add)
  (let* ([repository (git-mode:current-repository)] [name (ask:line "Remote name: ")])
    (list name (ask:line "Remote url: " (%url-like repository name)))))

(commands:define-command (add [name+url (%read-add)] [arguments (transient:arguments remote-menu)])
  "Adds a remote, fetching it with -f, and as git-remotes:set-push-default says, makes it remote.pushDefault."
  (%check 'git-remotes:add arguments)
  (let* ([repository (git-mode:current-repository)] [name (car name+url)] [url (cadr name+url)]
         [how (set-push-default)] [unset? (not (git:config repository "remote.pushDefault"))]
         [set? (cond
                 [(string? how) (and unset? (string=? how name))]
                 [(eq? how 'never) #f]
                 [(eq? how 'ask) (ask:y-or-n? (string-append "Set remote.pushDefault to \"" name "\"? "))]
                 [else (and unset? (ask:y-or-n? (string-append "Set remote.pushDefault to \"" name "\"? ")))])])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (git:run repository (append '("remote" "add") (if (member "-f" arguments) '("-f") '()) (list name url)))
        (when set? (git:set-config! repository "remote.pushDefault" name))))))

(define (%push-remote-keys repository)
  (filter (lambda (l) (fx> (string-length l) 0))
          (map (lambda (l) (let loop ([i 0]) (if (or (fx= i (string-length l)) (char=? (string-ref l i) #\space)) (substring l 0 i) (loop (fx+ i 1)))))
               (git:output-lines (git:query repository '("config" "--get-regexp" "^branch\\..*\\.pushremote$"))))))

(define (%cleanup-push-variables! repository old new)
  (when (equal? (git:config repository "remote.pushDefault") old)
    (git:set-config! repository "remote.pushDefault" new))
  (for-each (lambda (key) (when (equal? (git:config repository key) old) (git:set-config! repository key new)))
            (guard (c [(git:failed-condition? c) '()]) (%push-remote-keys repository))))

(define (%read-rename)
  (let ([old (git-mode:read-remote "Rename remote")])
    (list old (ask:line (string-append "Rename " old " to: ")))))

(commands:define-command (rename [old+new (%read-rename)])
  "Renames a remote, and the push settings that name it."
  (let ([repository (git-mode:current-repository)] [old (car old+new)] [new (cadr old+new)])
    (unless (string=? old new)
      (git-mode:call-with-failures-reported repository
        (lambda ()
          (git:run repository (list "remote" "rename" old new))
          (%cleanup-push-variables! repository old new))))))

(commands:define-command (remove [remote (git-mode:read-remote "Delete remote")])
  "Removes a remote, and unsets the push settings that name it."
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (git:run repository (list "remote" "rm" remote))
        (%cleanup-push-variables! repository remote #f)))))

(commands:define-command (prune [remote (git-mode:read-remote "Prune stale branches of remote")])
  "Deletes the tracking branches of REMOTE's branches that are gone."
  (%start! (git-mode:current-repository) (list "remote" "prune" remote)))

(define (%matches? pattern ref)
  (let ([star (let loop ([i 0]) (cond [(fx= i (string-length pattern)) #f] [(char=? (string-ref pattern i) #\*) i] [else (loop (fx+ i 1))]))])
    (if star
        (let ([before (substring pattern 0 star)] [after (substring pattern (fx+ star 1) (string-length pattern))])
          (and (fx>= (string-length ref) (fx+ (string-length before) (string-length after)))
               (string=? before (substring ref 0 (string-length before)))
               (string=? after (substring ref (fx- (string-length ref) (string-length after)) (string-length ref)))))
        (string=? pattern ref))))

(define (%refspec-parts spec)
  (let* ([spec (if (and (fx> (string-length spec) 0) (char=? (string-ref spec 0) #\+)) (substring spec 1 (string-length spec)) spec)]
         [colon (let loop ([i 0]) (cond [(fx= i (string-length spec)) #f] [(char=? (string-ref spec i) #\:) i] [else (loop (fx+ i 1))]))])
    (if colon (values (substring spec 0 colon) (substring spec (fx+ colon 1) (string-length spec))) (values spec #f))))

(commands:define-command (prune-refspecs [remote (git-mode:read-remote "Prune refspecs of remote")])
  "Removes REMOTE's fetch refspecs that match no ref there, and the tracking branches they made."
  (let* ([repository (git-mode:current-repository)] [key (string-append "remote." remote ".fetch")]
         [specs (git:config-all repository key)]
         [refs (map car (git-mode:ls-remote repository remote '()))]
         [stale (filter (lambda (spec) (let-values ([(source target) (%refspec-parts spec)]) (and target (not (exists (lambda (r) (%matches? source r)) refs))))) specs)]
         [tracking (map (lambda (b) (string-append "refs/remotes/" b))
                        (filter (lambda (b) (string=? (%remote-of b) remote)) (git:remote-branches repository)))]
         [made (map (lambda (spec) (let-values ([(source target) (%refspec-parts spec)]) (filter (lambda (ref) (%matches? target ref)) tracking))) stale)])
    (cond
      [(null? stale) (ask:message (string-append "No stale refspecs for remote \"" remote "\""))]
      [(fx= (length stale) (length specs))
       (case (ask:multiple-choice (string-append "All of " remote "'s refspecs are stale.  ")
               (list (ask:option "d" "replace with default refspec" 'default) (ask:option "r" "remove remote" 'remove) (ask:option "a" "abort" #f)))
         [(default) (git-mode:call-with-failures-reported repository
                      (lambda () (git:set-config! repository key (string-append "+refs/heads/*:refs/remotes/" remote "/*"))))]
         [(remove) (commands:run remove remote)]
         [else (error 'git-remotes:prune-refspecs "Abort")])]
      [else
       (git-mode:confirm (git-mode:confirmation prune-stale-refspecs)
                         (cond
                           [(pair? (cdr stale))
                            (git-mode:question-with-items
                              (map (lambda (spec refs) (fold-left (lambda (acc ref) (string-append acc "\n  " ref)) spec refs)) stale made)
                              (format "Prune ~a stale refspecs and ~a branches? " (length stale) (apply + (map length made))))]
                           [(null? (car made)) (string-append "Prune stale refspec " (car stale) "? ")]
                           [(null? (cdar made)) (string-append "Prune stale refspec " (car stale) " and branch " (caar made) "? ")]
                           [else (git-mode:question-with-items (car made) (format "Prune stale refspec ~a and ~a branches? " (car stale) (length (car made))))]))
       (git-mode:call-with-failures-reported repository
         (lambda ()
           (for-each
             (lambda (spec refs)
               (git:run repository (list "config" "--fixed-value" "--unset" key spec))
               (for-each (lambda (ref) (git:run repository (list "update-ref" "-d" ref))) refs))
             stale made)))])))

(define (%show-menu! menu)
  (let ([repository (git-mode:current-repository)])
    (set! %state #f)
    (set! %menu-repository repository)
    (transient:show! menu)
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%read-state! repository)))))))

(commands:define-command (push) "Shows the push menu." (%show-menu! push-menu))

(commands:define-command (pull) "Shows the pull menu." (%show-menu! pull-menu))

(commands:define-command (fetch) "Shows the fetch menu." (%show-menu! fetch-menu))

(transient:add! push-menu "Arguments"
  (transient:switch "- f" "Force with lease" "--force-with-lease")
  (transient:switch "- F" "Force" "--force")
  (transient:switch "- h" "Disable hooks" "--no-verify")
  (transient:switch "- n" "Dry run" "--dry-run")
  (transient:switch "- T" "Include all tags" "--tags")
  (transient:switch "- t" "Include related annotated tags" "--follow-tags"))
(transient:add! push-menu (lambda () (string-append "Push " (%branch-name) " to"))
  (transient:command "p" %push-description push-to-push-remote)
  (transient:command "u" %upstream-description push-to-upstream)
  (transient:command "e" "elsewhere" push-elsewhere))
(transient:add! pull-menu "Arguments"
  (transient:switch "- f" "Fast-forward only" "--ff-only")
  (transient:switch "- r" "Rebase local commits" "--rebase")
  (transient:switch "- F" "Force" "--force"))
(transient:add! pull-menu (lambda () (string-append "Pull into " (%branch-name) " from"))
  (transient:command "p" %pull-description pull-from-push-remote)
  (transient:command "u" %upstream-description pull-from-upstream)
  (transient:command "e" "elsewhere" pull-elsewhere))
(transient:add! fetch-menu "Arguments"
  (transient:switch "- p" "Prune deleted branches" "--prune")
  (transient:switch "- t" "Fetch all tags" "--tags")
  (transient:switch "- F" "Force" "--force"))
(transient:add-computed! fetch-menu "Fetch from"
  (lambda ()
    (append
      (list (transient:command "p" (lambda () (let ([r (and %state (%branch-state-push-remote %state))]) (or r "pushRemote, setting that")))
                               fetch-from-push-remote))
      (if (or (not %state) (%fetch-upstream-description)) (list (transient:command "u" (lambda () (or (%fetch-upstream-description) "…")) fetch-from-upstream)) '())
      (list (transient:command "e" "elsewhere" fetch-elsewhere)
            (transient:command "a" "all remotes" fetch-all)))))
(transient:add! git-mode:dispatch-menu #f
  (transient:command "f" "Fetch" fetch)
  (transient:command "F" "Pull" pull)
  (transient:command "P" "Push" push))
(keys:bind! git-mode:keymap "P" push)
(keys:bind! git-mode:keymap "F" pull)
(keys:bind! git-mode:keymap "f" fetch)
(transient:add! push-menu "Push"
  (transient:command "o" "another branch" push-other)
  (transient:command "r" "explicit refspecs" push-refspecs)
  (transient:command "m" "matching branches" push-matching)
  (transient:command "T" "a tag" push-tag)
  (transient:command "t" "all tags" push-tags))
(transient:add! push-menu "Configure" (transient:command "C" "Set variables..." git-branches:configure-current))
(transient:add-computed! pull-menu "Fetch from"
  (lambda ()
    (if (pull-or-fetch?)
        (list (transient:command "f" "remotes" fetch-all) (transient:command "F" "remotes and prune" fetch-all (list "--prune")))
        '())))
(transient:add-computed! pull-menu "Fetch"
  (lambda ()
    (if (pull-or-fetch?)
        (list (transient:command "o" "another branch" fetch-branch) (transient:command "s" "explicit refspec" fetch-refspec))
        '())))
(transient:add-computed! pull-menu "Configure"
  (lambda ()
    (let ([branch (and %state (%branch-state-branch %state))])
      (append (if (and %state (not branch)) '() (list (git-branches:rebase-variable "r" branch)))
              (list (transient:command "C" "variables..." git-branches:configure-current))))))
(transient:add! fetch-menu "Fetch"
  (transient:command "o" "another branch" fetch-branch)
  (transient:command "r" "explicit refspec" fetch-refspec))
(transient:add! fetch-menu "Configure" (transient:command "C" "variables..." git-branches:configure-current))
(transient:add-computed! remote-menu (lambda () (string-append "Variables of " (%remote-name)))
  (lambda () (if (show-configuration?) (%variable-entries) '())))
(transient:add! remote-menu "Arguments for add" (transient:switch "- f" "Fetch after add" "-f"))
(transient:add! remote-menu "Actions"
  (transient:command "a" "Add" add)
  (transient:command "r" "Rename" rename)
  (transient:command "k" "Remove" remove)
  (transient:command "C" "Configure..." configure)
  (transient:command "p" "Prune stale branches" prune)
  (transient:command "P" "Prune stale refspecs" prune-refspecs))
(transient:add-computed! configure-menu (lambda () (string-append "Configure " (%remote-name))) %variable-entries)
(transient:add! git-mode:dispatch-menu #f (transient:command "M" "Remote" show-remote-menu))
(keys:bind! git-mode:keymap "M" show-remote-menu)
(keys:remap! git-mode:remote-section-keys git-mode:delete-thing remove)
(keys:bind! git-mode:remote-section-keys "R" rename)

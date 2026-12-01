#!tuna
(import (processes) (diff) (git state) (hooks) (options))

(options:define-option program "git" string? "The git program run.")

(options:define-option global-arguments
  '("--no-pager" "--literal-pathspecs" "-c" "core.preloadindex=true" "-c" "log.showSignature=false"
    "-c" "color.ui=false" "-c" "color.diff=false" "-c" "diff.noPrefix=false" "-c" "diff.mnemonicPrefix=false"
    "-c" "diff.srcPrefix=a/" "-c" "diff.dstPrefix=b/" "-c" "diff.suppressBlankEmpty=false" "-c" "core.quotePath=false")
  (lambda (v) (and (list? v) (for-all string? v)))
  "Arguments put before every subcommand, so a user's git configuration cannot change the output git parses.")

(options:define-option environment
  '(("GIT_TERMINAL_PROMPT" . "0") ("SSH_ASKPASS" . "false") ("SSH_ASKPASS_REQUIRE" . "force") ("LC_ALL" . "C.UTF-8"))
  processes:environment?
  "Variables added to git's environment: git and ssh fail at once rather than ask on a terminal Tuna does not have, and a repository's core.sshCommand applies.")

(options:define-option diff-arguments '() (lambda (v) (and (list? v) (for-all string? v)))
  "The diff switches the user wants, such as \"--histogram\" or \"-w\", which a caller passes to git:diff; a Git buffer sets it locally.")

(options:define-option command-log-size 32 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many commands each repository's log keeps.")

(hooks:define-hook command-updated
  "Called with a repository and a command when the command is queued, starts, gets output and ends.")

(hooks:define-hook command-ended
  "Called with a repository and a command after the command ends, whatever its status.")

(define-enumeration untracked-listing (normal all no) %untracked-listings)

(define (command? v) (%command? v))

(define-condition-type &failed &error %make-failed failed-condition? (command failure-command))

(define-record-type (%status %make-status status?)
  (sealed #t)
  (fields branch head upstream ahead behind entries untracked))

(define-record-type (%entry %make-entry entry?)
  (sealed #t)
  (fields path-bytes original-path-bytes index worktree))

(define-record-type (%commit %make-commit commit?)
  (sealed #t)
  (fields name short-name refs subject))

(define-record-type (%details %make-details details?)
  (sealed #t)
  (fields name short-name refs author author-date committer committer-date parents message))

(define-record-type (%related %make-related related?)
  (sealed #t)
  (fields merged contained follows precedes))

(define-enumeration branch-scope (local all mixed) %branch-scopes)

(define-record-type (%branch %make-branch branch?)
  (sealed #t)
  (fields name full-name current? upstream gone? ahead behind subject symbolic?))

(define-record-type (%tag %make-tag tag?)
  (sealed #t)
  (fields name subject annotated?))

(define-record-type (%tag-details %make-tag-details tag-details?)
  (sealed #t)
  (fields tagger date message))

(define-enumeration file-state (up-to-date modified added conflict removed missing) %file-states)

(define-enumeration stash-part (both index worktree) %stash-parts)

(define-enumeration stash-including (tracked untracked ignored) %stash-includings)

(module %internals
  (check-repository check-arguments check-paths check-start-options repository-vector call-git logged-command start-command
   failure-condition summary-of output-of bytes-join split-bytes lines text with-slash
   status-of untracked-of commits-of refs-of starts-with? first-commit? paths-input stop-command! state-of log-of)

  (define (repository-vector root git-folder) (vector 'git-repository root git-folder))

  (define (check-repository who v)
    (unless (and (vector? v) (fx= (vector-length v) 3) (eq? (vector-ref v 0) 'git-repository))
      (assertion-violation who "not a repository" v)))

  (define (check-arguments who v)
    (unless (and (list? v) (for-all string? v))
      (assertion-violation who "not a list of strings" v)))

  ;; git runs in the repository's root with its own streams, so a caller
  ;; may add to its environment only.
  (define (check-start-options who options wrapper)
    (unless (or (not wrapper) (procedure? wrapper))
      (assertion-violation who "not a procedure or #f" wrapper))
    (when options
      (unless (processes:options? options)
        (assertion-violation who "not processes:options" options))
      (when (or (processes:options-directory options) (processes:options-terminal options)
                (processes:options-separate-stderr options) (processes:options-full-log options))
        (assertion-violation who (format "~a takes an environment only" who) options))))

  (define (check-paths who v)
    (unless (and (list? v) (pair? v) (for-all (lambda (p) (or (string? p) (bytevector? p))) v))
      (assertion-violation who "not a list of paths, strings or bytevectors" v)))

  (define (text bytes) (utf8->string bytes))

  (define (with-slash path)
    (if (and (fx> (string-length path) 0) (char=? (string-ref path (fx- (string-length path) 1)) #\/))
        path
        (string-append path "/")))

  (define (bytes-join parts)
    (let-values ([(out done) (open-bytevector-output-port)])
      (for-each (lambda (p) (put-bytevector out p)) parts)
      (done)))

  (define (split-bytes bytes separator)
    (let ([n (bytevector-length bytes)])
      (let loop ([start 0] [i 0] [acc '()])
        (cond
          [(fx= i n)
           (reverse (if (fx= start n) acc (cons (let ([p (make-bytevector (fx- n start))])
                                                  (bytevector-copy! bytes start p 0 (fx- n start))
                                                  p)
                                                acc)))]
          [(fx= (bytevector-u8-ref bytes i) separator)
           (let ([p (make-bytevector (fx- i start))])
             (bytevector-copy! bytes start p 0 (fx- i start))
             (loop (fx+ i 1) (fx+ i 1) (cons p acc)))]
          [else (loop start (fx+ i 1) acc)]))))

  (define (lines bytes) (map text (split-bytes bytes 10)))

  (define (paths-input paths)
    (bytes-join (fold-right (lambda (p acc) (cons* (if (string? p) (string->utf8 p) p) #vu8(0) acc)) '() paths)))

  (define (output-of command) (bytes-join (reverse (%command-parts command))))

  (define (starts-with? s prefix)
    (and (fx>= (string-length s) (string-length prefix))
         (string=? (substring s 0 (string-length prefix)) prefix)))

  (define (trim s)
    (let* ([n (string-length s)]
           [start (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
           [end (let loop ([i n]) (if (and (fx> i start) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
      (substring s start end)))

  (define (summary-of output)
    (let* ([ls (filter (lambda (l) (not (string=? (trim l) ""))) (lines output))]
           [marked (filter (lambda (l) (or (starts-with? l "fatal:") (starts-with? l "error:"))) ls)])
      (cond
        [(pair? marked)
         (let ([l (car (reverse marked))])
           (trim (substring l 6 (string-length l))))]
        [(pair? ls) (trim (car (reverse ls)))]
        [else "git failed"])))

  (define (failure-condition command)
    (condition (%make-failed command) (make-who-condition 'git)
               (make-message-condition (summary-of (output-of command)))))

  (define (environment-with extra)
    (let ([base (environment)])
      (append (filter (lambda (pair) (not (assoc (car pair) extra))) base) extra)))

  ;; Queries take no optional lock, such as the one git status takes to
  ;; refresh the index, so a command running beside one never finds the
  ;; index locked.
  (define (call-git root arguments input)
    (let-values ([(status out err)
                  (processes:run (program) (append '("--no-optional-locks") (global-arguments) arguments) input
                    (processes:options [directory root] [environment (environment)] [separate-stderr #t]))])
      (values status out err)))

  (define (state-of repository)
    (let ([root (vector-ref repository 1)])
      (or (hashtable-ref states root #f)
          (let ([s (make-state '() '() #f)])
            (hashtable-set! states root s)
            s))))

  (define (log-of repository) (state-log (state-of repository)))

  (define (log! state command)
    (let* ([log (append (state-log state) (list command))]
           [extra (fx- (length log) (command-log-size))])
      (state-log-set! state (if (fx> extra 0) (list-tail log extra) log))))

  (define (updated command) (command-updated (%command-repository command) command))

  (define (start-next! state)
    (when (and (not (state-running state)) (pair? (state-queue state)))
      (let ([entry (car (state-queue state))])
        (state-queue-set! state (cdr (state-queue state)))
        (state-running-set! state (car entry))
        ((cdr entry)))))

  (define (note-output! command bytes stdout?)
    (unless (eof-object? bytes)
      (%command-parts-set! command (cons bytes (%command-parts command)))
      (when stdout?
        (%command-out-parts-set! command (cons bytes (%command-out-parts command))))
      (updated command)))

  ;; on-end runs before git:command-ended, so a starter can mark the
  ;; command canceled before the hook's entries read it.
  (define (end! state command status on-end)
    (when (condition? status)
      (note-output! command (string->utf8 (string-append (if (message-condition? status) (condition-message status) "git did not start") "\n")) #f))
    (%command-exit-set! command (if (fixnum? status) status 127))
    (%command-process-set! command #f)
    (when (eq? (state-running state) command)
      (state-running-set! state #f))
    (updated command)
    (on-end command)
    (command-ended (%command-repository command) command)
    (start-next! state))

  (define (enqueue! command starter)
    (let ([state (state-of (%command-repository command))])
      (log! state command)
      (state-queue-set! state (append (state-queue state) (list (cons command starter))))
      (updated command)
      (start-next! state)))

  ;; A command keeps standard output apart from standard error, which
  ;; joins the log only, so git:run returns what git printed alone.
  (define (start-command repository arguments input extra-environment wrapper on-end)
    (let ([command (%make-command repository arguments #f '() '() #f #f #f)]
          [root (vector-ref repository 1)])
      (enqueue! command
        (lambda ()
          (let ([state (state-of repository)])
            (if (%command-stopped? command)
                (end! state command -1 on-end)
                (let* ([log-output (lambda (bytes end) (note-output! command bytes #t))]
                       [log-errors (lambda (bytes end) (note-output! command bytes #f))]
                       [process
                        (guard (c [(not (cancelled? c)) (end! state command c on-end) #f])
                          (processes:start (program) (append (global-arguments) arguments)
                            (if wrapper (wrapper log-output) log-output)
                            (lambda (status) (end! state command status on-end))
                            (processes:options [directory root] [environment (environment-with extra-environment)])
                            (if wrapper (wrapper log-errors) log-errors)))])
                  (when process
                    (%command-process-set! command process)
                    (updated command)
                    (if input (processes:send! process input))
                    (processes:close-input! process)))))))
      command))

  (define (logged-command repository arguments input extra-environment wrapper on-end)
    (suspend
      (lambda (resume)
        (start-command repository arguments input extra-environment wrapper
          (lambda (command)
            (on-end command)
            (resume
              (lambda ()
                (if (eqv? (%command-exit command) 0)
                    (bytes-join (reverse (%command-out-parts command)))
                    (raise (failure-condition command))))))))))

  (define (stop-command! command)
    (cond
      [(%command-exit command) (error 'git:stop! "Process isn't running")]
      [(%command-process command) (processes:stop! (%command-process command))]
      [else (%command-stopped?-set! command #t)]))

  (define (letter->change c)
    (case c
      [(#\.) 'unmodified]
      [(#\M) 'modified]
      [(#\T) 'type-changed]
      [(#\A) 'added]
      [(#\D) 'deleted]
      [(#\R) 'renamed]
      [(#\C) 'copied]
      [(#\U) 'unmerged]
      [else 'unmodified]))

  (define (after-fields bytes count)
    (let ([n (bytevector-length bytes)])
      (let loop ([i 0] [spaces 0])
        (cond
          [(fx= spaces count) (let ([p (make-bytevector (fx- n i))]) (bytevector-copy! bytes i p 0 (fx- n i)) p)]
          [(fx= i n) #vu8()]
          [(fx= (bytevector-u8-ref bytes i) 32) (loop (fx+ i 1) (fx+ spaces 1))]
          [else (loop (fx+ i 1) spaces)]))))

  (define (status-of output untracked)
    (let loop ([tokens (split-bytes output 0)] [branch #f] [head #f] [upstream #f] [ahead 0] [behind 0] [entries '()])
      (define (header-value line prefix) (substring line (string-length prefix) (string-length line)))
      (if (null? tokens)
          (%make-status branch head upstream ahead behind (reverse entries) untracked)
          (let* ([token (car tokens)]
                 [kind (if (fx> (bytevector-length token) 1) (integer->char (bytevector-u8-ref token 0)) #\space)])
            (case kind
              [(#\#)
               (let ([line (text token)])
                 (cond
                   [(starts-with? line "# branch.oid ")
                    (let ([v (header-value line "# branch.oid ")])
                      (loop (cdr tokens) branch (and (not (string=? v "(initial)")) v) upstream ahead behind entries))]
                   [(starts-with? line "# branch.head ")
                    (let ([v (header-value line "# branch.head ")])
                      (loop (cdr tokens) (and (not (string=? v "(detached)")) v) head upstream ahead behind entries))]
                   [(starts-with? line "# branch.upstream ")
                    (loop (cdr tokens) branch head (header-value line "# branch.upstream ") ahead behind entries)]
                   [(starts-with? line "# branch.ab ")
                    (let* ([v (header-value line "# branch.ab ")]
                           [space (let find ([i 0]) (if (char=? (string-ref v i) #\space) i (find (fx+ i 1))))])
                      (loop (cdr tokens) branch head upstream
                            (string->number (substring v 1 space))
                            (string->number (substring v (fx+ space 2) (string-length v)))
                            entries))]
                   [else (loop (cdr tokens) branch head upstream ahead behind entries)]))]
              [(#\1 #\2 #\u)
               (let* ([xy (cons (integer->char (bytevector-u8-ref token 2)) (integer->char (bytevector-u8-ref token 3)))]
                      [path (after-fields token (case kind [(#\1) 8] [(#\2) 9] [else 10]))]
                      [original (and (char=? kind #\2) (pair? (cdr tokens)) (cadr tokens))]
                      [entry (if (char=? kind #\u)
                                 (%make-entry path #f 'unmerged 'unmerged)
                                 (%make-entry path original (letter->change (car xy)) (letter->change (cdr xy))))])
                 (loop (if original (cddr tokens) (cdr tokens)) branch head upstream ahead behind (cons entry entries)))]
              [else (loop (cdr tokens) branch head upstream ahead behind entries)])))))

  (define (bytes<? a b)
    (let ([na (bytevector-length a)] [nb (bytevector-length b)])
      (let loop ([i 0])
        (cond
          [(fx= i nb) #f]
          [(fx= i na) #t]
          [(fx= (bytevector-u8-ref a i) (bytevector-u8-ref b i)) (loop (fx+ i 1))]
          [else (fx< (bytevector-u8-ref a i) (bytevector-u8-ref b i))]))))

  (define (untracked-of output)
    (list-sort bytes<? (split-bytes output 0)))

  (define (commits-of output)
    (map (lambda (line)
           (let ([fields (split-bytes (string->utf8 line) 0)])
             (%make-commit (text (list-ref fields 0)) (text (list-ref fields 1))
                           (refs-of (if (fx> (length fields) 2) (text (list-ref fields 2)) ""))
                           (if (fx> (length fields) 3) (text (list-ref fields 3)) ""))))
         (filter (lambda (l) (not (string=? l ""))) (lines output))))

  (define (refs-of decoration)
    (let loop ([i 0] [start 0] [acc '()])
      (define (piece) (substring decoration start i))
      (define (ref s) (if (starts-with? s "HEAD -> ") (substring s 8 (string-length s)) s))
      (cond
        [(fx= i (string-length decoration))
         (reverse (if (fx= start i) acc (cons (ref (piece)) acc)))]
        [(and (char=? (string-ref decoration i) #\,) (fx< (fx+ i 1) (string-length decoration))
              (char=? (string-ref decoration (fx+ i 1)) #\space))
         (loop (fx+ i 2) (fx+ i 2) (cons (ref (piece)) acc))]
        [else (loop (fx+ i 1) start acc)])))

  (define (first-commit? repository)
    (let-values ([(status out err) (call-git (vector-ref repository 1) '("rev-parse" "--verify" "-q" "HEAD") #f)])
      (not (eqv? status 0)))))

(import %internals)

(define (find-repository folder)
  (unless (and (string? folder) (fx> (string-length folder) 0) (char=? (string-ref folder 0) #\/))
    (assertion-violation 'git:find-repository "not an absolute path" folder))
  (and (file-directory? folder)
       (let-values ([(status out err) (call-git folder '("rev-parse" "--show-toplevel" "--absolute-git-dir") #f)])
         (and (eqv? status 0)
              (let ([ls (lines out)])
                (and (fx= (length ls) 2)
                     (repository-vector (with-slash (car ls)) (with-slash (cadr ls)))))))))

(define (repository? v)
  (and (vector? v) (fx= (vector-length v) 3) (eq? (vector-ref v 0) 'git-repository)))

(define (repository-root repository)
  (check-repository 'git:repository-root repository)
  (vector-ref repository 1))

(define (repository-git-folder repository)
  (check-repository 'git:repository-git-folder repository)
  (vector-ref repository 2))

(define (repository-name repository)
  (check-repository 'git:repository-name repository)
  (let* ([root (vector-ref repository 1)] [end (fx- (string-length root) 1)])
    (let loop ([i (fx- end 1)])
      (cond
        [(fx< i 0) (substring root 0 end)]
        [(char=? (string-ref root i) #\/) (substring root (fx+ i 1) end)]
        [else (loop (fx- i 1))]))))

(define (%check-input who input)
  (unless (or (not input) (bytevector? input))
    (assertion-violation who "not a bytevector or #f" input)))

(define query
  (case-lambda
    [(repository arguments) (query repository arguments #f)]
    [(repository arguments input)
     (check-repository 'git:query repository)
     (check-arguments 'git:query arguments)
     (%check-input 'git:query input)
     (let-values ([(status out err) (call-git (vector-ref repository 1) arguments input)])
       (if (eqv? status 0)
           out
           (let ([command (%make-command repository arguments status (list err out) (list out) #f #f #f)])
             (raise (failure-condition command)))))]))

(define (%ignore-command command) (void))

(define run
  (case-lambda
    [(repository arguments) (run repository arguments #f #f #f %ignore-command)]
    [(repository arguments input) (run repository arguments input #f #f %ignore-command)]
    [(repository arguments input options) (run repository arguments input options #f %ignore-command)]
    [(repository arguments input options wrapper) (run repository arguments input options wrapper %ignore-command)]
    [(repository arguments input options wrapper on-end)
     (check-repository 'git:run repository)
     (check-arguments 'git:run arguments)
     (%check-input 'git:run input)
     (check-start-options 'git:run options wrapper)
     (unless (procedure? on-end)
       (assertion-violation 'git:run "not a procedure" on-end))
     (logged-command repository arguments input (or (and options (processes:options-environment options)) '()) wrapper on-end)]))

(define start
  (case-lambda
    [(repository arguments on-end) (start repository arguments on-end #f #f)]
    [(repository arguments on-end options) (start repository arguments on-end options #f)]
    [(repository arguments on-end options wrapper)
     (check-repository 'git:start repository)
     (check-arguments 'git:start arguments)
     (unless (procedure? on-end)
       (assertion-violation 'git:start "not a procedure" on-end))
     (check-start-options 'git:start options wrapper)
     (start-command repository arguments #f
                    (or (and options (processes:options-environment options)) '())
                    wrapper on-end)]))

(define (init folder)
  (unless (and (string? folder) (fx> (string-length folder) 0) (char=? (string-ref folder 0) #\/))
    (assertion-violation 'git:init "not an absolute path" folder))
  (let-values ([(status out err) (call-git "/" (list "init" "--" folder) #f)])
    (let ([repository (find-repository folder)])
      (unless (and (eqv? status 0) repository)
        (raise (failure-condition (%make-command (repository-vector (with-slash folder) "") '("init") status (list err out) (list out) #f #f #f))))
      (let ([command (%make-command repository '("init") status (list err out) (list out) #f #f #f)])
        (let ([state (state-of repository)])
          (state-log-set! state (append (state-log state) (list command))))
        (command-updated repository command)
        (command-ended repository command)
        repository))))

(define (failure-summary condition)
  (unless (failed-condition? condition)
    (assertion-violation 'git:failure-summary "not a git:&failed condition" condition))
  (condition-message condition))

(define (commands repository)
  (check-repository 'git:commands repository)
  (log-of repository))

(define (command-arguments command)
  (unless (command? command)
    (assertion-violation 'git:command-arguments "not a command" command))
  (%command-arguments command))

(define (command-exit command)
  (unless (command? command)
    (assertion-violation 'git:command-exit "not a command" command))
  (%command-exit command))

(define (command-canceled? command)
  (unless (command? command)
    (assertion-violation 'git:command-canceled? "not a command" command))
  (%command-canceled? command))

(define (command-output command)
  (unless (command? command)
    (assertion-violation 'git:command-output "not a command" command))
  (utf8->string (output-of command)))

(define (set-command-canceled! command)
  (unless (command? command)
    (assertion-violation 'git:set-command-canceled! "not a command" command))
  (%command-canceled?-set! command #t))

(define (running repository)
  (check-repository 'git:running repository)
  (state-running (state-of repository)))

(define (queued? repository)
  (check-repository 'git:queued? repository)
  (let ([state (state-of repository)])
    (or (and (state-running state) #t) (pair? (state-queue state)))))

(define (stop! command)
  (unless (command? command)
    (assertion-violation 'git:stop! "not a command" command))
  (stop-command! command))

(define (status repository)
  (check-repository 'git:status repository)
  (let ([output (query repository '("status" "--porcelain=v2" "--branch" "-z" "--untracked-files=no"))])
    (status-of output (untracked repository #f))))

(define (%checked who check message accessor)
  (lambda (v)
    (unless (check v)
      (assertion-violation who message v))
    (accessor v)))

(define (status-branch status)
  ((%checked 'git:status-branch status? "not a status" %status-branch) status))

(define (status-head status)
  ((%checked 'git:status-head status? "not a status" %status-head) status))

(define (status-upstream status)
  ((%checked 'git:status-upstream status? "not a status" %status-upstream) status))

(define (status-ahead status)
  ((%checked 'git:status-ahead status? "not a status" %status-ahead) status))

(define (status-behind status)
  ((%checked 'git:status-behind status? "not a status" %status-behind) status))

(define (status-entries status)
  ((%checked 'git:status-entries status? "not a status" %status-entries) status))

(define (status-untracked status)
  ((%checked 'git:status-untracked status? "not a status" %status-untracked) status))

(define (entry-path entry)
  (utf8->string ((%checked 'git:entry-path entry? "not a status entry" %entry-path-bytes) entry)))

(define (entry-path-bytes entry)
  ((%checked 'git:entry-path-bytes entry? "not a status entry" %entry-path-bytes) entry))

(define (entry-original-path entry)
  (let ([b ((%checked 'git:entry-original-path entry? "not a status entry" %entry-original-path-bytes) entry)])
    (and b (utf8->string b))))

(define (entry-original-path-bytes entry)
  ((%checked 'git:entry-original-path-bytes entry? "not a status entry" %entry-original-path-bytes) entry))

(define (entry-index entry)
  ((%checked 'git:entry-index entry? "not a status entry" %entry-index) entry))

(define (entry-worktree entry)
  ((%checked 'git:entry-worktree entry? "not a status entry" %entry-worktree) entry))

(define (untracked repository listing)
  (check-repository 'git:untracked repository)
  (unless (or (not listing) (memq listing (enum-set->list (enum-set-universe (%untracked-listings)))))
    (assertion-violation 'git:untracked "not a git:untracked-listing or #f" listing))
  (let ([how (or listing
                 (let ([setting (config repository "status.showUntrackedFiles")])
                   (cond
                     [(member setting '("no" "false" "off" "0")) 'no]
                     [(equal? setting "all") 'all]
                     [else 'normal])))])
    (if (eq? how 'no)
        '()
        (untracked-of
          (query repository
                 (append '("ls-files" "--others" "--exclude-standard" "-z")
                         (if (eq? how 'normal) '("--directory" "--no-empty-directory") '())))))))

(define (diff repository arguments)
  (check-repository 'git:diff repository)
  (check-arguments 'git:diff arguments)
  (diff:parse (query repository (append '("diff" "-p" "--no-ext-diff" "--no-textconv") arguments))))

(define (%check-revision who revision)
  (unless (string? revision)
    (assertion-violation who "not a string" revision)))

(define show
  (case-lambda
    [(repository revision arguments) (show repository revision arguments '())]
    [(repository revision arguments files)
     (check-repository 'git:show repository)
     (%check-revision 'git:show revision)
     (check-arguments 'git:show arguments)
     (check-arguments 'git:show files)
     (diff:parse (query repository (append '("show" "--format=" "-p" "--cc" "--no-ext-diff" "--no-textconv") arguments
                                           (list revision "--") files)))]))

;; git pairs a rename only when the pathspec holds both its paths.
(define (%external-arguments who external files)
  (unless (string? external)
    (assertion-violation who "not a string" external))
  (unless (and (list? files) (pair? files) (for-all diff:file? files))
    (assertion-violation who "not a list of file diffs" files))
  (values (list "-c" (string-append "diff.external=" external))
          (cons "--" (fold-right
                       (lambda (f paths)
                         (let ([old (diff:file-old-path f)] [new (diff:file-path f)])
                           (if (and old (not (string=? old new))) (cons* old new paths) (cons new paths))))
                       '() files))))

(define (diff-with repository arguments external files)
  (check-repository 'git:diff-with repository)
  (check-arguments 'git:diff-with arguments)
  (let-values ([(config pathspec) (%external-arguments 'git:diff-with external files)])
    (query repository (append config '("diff" "--ext-diff") arguments pathspec))))

(define (show-with repository revision arguments external files)
  (check-repository 'git:show-with repository)
  (%check-revision 'git:show-with revision)
  (check-arguments 'git:show-with arguments)
  (let-values ([(config pathspec) (%external-arguments 'git:show-with external files)])
    (query repository (append config '("show" "--format=" "--ext-diff") arguments (list revision) pathspec))))

(define (%without-final-newlines s)
  (let loop ([end (string-length s)])
    (if (and (fx> end 0) (char=? (string-ref s (fx- end 1)) #\newline))
        (loop (fx- end 1))
        (substring s 0 end))))

(define (commit-details repository revision)
  (check-repository 'git:commit-details repository)
  (%check-revision 'git:commit-details revision)
  (let* ([fields (split-bytes (query repository (list "show" "-s" "--format=%H%x00%h%x00%D%x00%an <%ae>%x00%ad%x00%cn <%ce>%x00%cd%x00%P%x00%B"
                                                       revision "--"))
                              0)]
         [field (lambda (i) (if (fx< i (length fields)) (text (list-ref fields i)) ""))]
         [parents (let loop ([s (field 7)] [i 0] [start 0] [acc '()])
                    (cond
                      [(fx= i (string-length s)) (reverse (if (fx< start i) (cons (substring s start i) acc) acc))]
                      [(char=? (string-ref s i) #\space) (loop s (fx+ i 1) (fx+ i 1) (if (fx< start i) (cons (substring s start i) acc) acc))]
                      [else (loop s (fx+ i 1) start acc)]))])
    (%make-details (field 0) (field 1) (refs-of (field 2)) (field 3) (field 4) (field 5) (field 6)
                   (if (null? parents)
                       '()
                       (commits-of (query repository (append '("log" "--no-walk=unsorted" "--format=%H%x00%h%x00%D%x00%s") parents '("--")))))
                   (%without-final-newlines (field 8)))))

(define (%related-branches repository relation revision remote?)
  (filter (lambda (b) (not (or (starts-with? b "(HEAD") (starts-with? b "HEAD -> "))))
          (map (lambda (l) (substring l 2 (string-length l)))
               (filter (lambda (l) (fx> (string-length l) 2))
                       (lines (query repository (append '("branch") (if remote? '("-a") '()) (list relation revision))))))))

(define (%tag-distance described)
  (let ([dash (let loop ([i (fx- (string-length described) 1)] [n 0])
                (cond
                  [(fx< i 0) #f]
                  [(char=? (string-ref described i) #\-) (if (fx= n 1) i (loop (fx- i 1) (fx+ n 1)))]
                  [else (loop (fx- i 1) n)]))])
    (and dash
         (let* ([rest (substring described (fx+ dash 1) (string-length described))]
                [count (let loop ([i 0]) (if (or (fx= i (string-length rest)) (char=? (string-ref rest i) #\-)) (substring rest 0 i) (loop (fx+ i 1))))])
           (cons (substring described 0 dash) (string->number count))))))

(define (%first-line bytes)
  (let ([ls (lines bytes)]) (and (pair? ls) (car ls))))

(define (%follows repository revision)
  (let-values ([(status out err) (call-git (vector-ref repository 1) (list "describe" "--long" "--tags" revision) #f)])
    (and (eqv? status 0) (let ([l (%first-line out)]) (and l (%tag-distance l))))))

(define (%precedes repository revision follows)
  (let-values ([(status out err) (call-git (vector-ref repository 1) (list "describe" "--contains" revision) #f)])
    (and (eqv? status 0)
         (let* ([l (or (%first-line out) "")]
                [tag (let loop ([i 0]) (if (or (fx= i (string-length l)) (memv (string-ref l i) '(#\~ #\^))) (substring l 0 i) (loop (fx+ i 1))))])
           (and (not (string=? tag "")) (not (and follows (string=? tag (car follows))))
                (let ([count (%first-line (query repository (list "rev-list" "--count" (string-append revision ".." tag) "--")))])
                  (cons tag (string->number count))))))))

(define (related-refs repository revision scope)
  (check-repository 'git:related-refs repository)
  (%check-revision 'git:related-refs revision)
  (unless (memq scope (enum-set->list (enum-set-universe (%branch-scopes))))
    (assertion-violation 'git:related-refs "not a git:branch-scope" scope))
  (let ([follows (%follows repository revision)])
    (%make-related (%related-branches repository "--merged" revision (eq? scope 'all))
                   (%related-branches repository "--contains" revision (memq scope '(all mixed)))
                   follows
                   (%precedes repository revision follows))))

(define (refs repository)
  (check-repository 'git:refs repository)
  (filter (lambda (l) (not (string=? l "")))
          (lines (query repository '("for-each-ref" "--sort=-committerdate" "--format=%(refname:short)" "refs/heads" "refs/remotes" "refs/tags")))))

(define (commits repository range count)
  (check-repository 'git:commits repository)
  (unless (string? range)
    (assertion-violation 'git:commits "not a string" range))
  (unless (or (not count) (and (fixnum? count) (fx> count 0)))
    (assertion-violation 'git:commits "not a positive count or #f" count))
  (commits-of
    (query repository
           (append '("log" "--format=%H%x00%h%x00%D%x00%s")
                   (if count (list "-n" (number->string count)) '())
                   (list range "--")))))

(define (commit-name commit)
  ((%checked 'git:commit-name commit? "not a commit" %commit-name) commit))

(define (commit-short-name commit)
  ((%checked 'git:commit-short-name commit? "not a commit" %commit-short-name) commit))

(define (commit-subject commit)
  ((%checked 'git:commit-subject commit? "not a commit" %commit-subject) commit))

(define (commit-refs commit)
  ((%checked 'git:commit-refs commit? "not a commit" %commit-refs) commit))

(define (details-name details) ((%checked 'git:details-name details? "not a commit's details" %details-name) details))

(define (details-short-name details) ((%checked 'git:details-short-name details? "not a commit's details" %details-short-name) details))

(define (details-refs details) ((%checked 'git:details-refs details? "not a commit's details" %details-refs) details))

(define (details-author details) ((%checked 'git:details-author details? "not a commit's details" %details-author) details))

(define (details-author-date details) ((%checked 'git:details-author-date details? "not a commit's details" %details-author-date) details))

(define (details-committer details) ((%checked 'git:details-committer details? "not a commit's details" %details-committer) details))

(define (details-committer-date details)
  ((%checked 'git:details-committer-date details? "not a commit's details" %details-committer-date) details))

(define (details-parents details) ((%checked 'git:details-parents details? "not a commit's details" %details-parents) details))

(define (details-message details) ((%checked 'git:details-message details? "not a commit's details" %details-message) details))

(define (related-merged related) ((%checked 'git:related-merged related? "not a commit's related refs" %related-merged) related))

(define (related-contained related) ((%checked 'git:related-contained related? "not a commit's related refs" %related-contained) related))

(define (related-follows related) ((%checked 'git:related-follows related? "not a commit's related refs" %related-follows) related))

(define (related-precedes related) ((%checked 'git:related-precedes related? "not a commit's related refs" %related-precedes) related))

(define (stashes repository)
  (check-repository 'git:stashes repository)
  (map (lambda (line)
         (let ([fields (split-bytes (string->utf8 line) 0)])
           (cons (text (car fields)) (if (pair? (cdr fields)) (text (cadr fields)) ""))))
       (filter (lambda (l) (not (string=? l ""))) (lines (query repository '("stash" "list" "--format=%gd%x00%gs"))))))

(define (stage repository paths)
  (check-repository 'git:stage repository)
  (check-paths 'git:stage paths)
  (run repository '("add" "--pathspec-from-file=-" "--pathspec-file-nul") (paths-input paths))
  (void))

(define (stage-intent-to-add repository paths)
  (check-repository 'git:stage-intent-to-add repository)
  (check-paths 'git:stage-intent-to-add paths)
  (run repository '("add" "--intent-to-add" "--pathspec-from-file=-" "--pathspec-file-nul") (paths-input paths))
  (void))

(define (stage-tracked repository paths)
  (check-repository 'git:stage-tracked repository)
  (when paths (check-paths 'git:stage-tracked paths))
  (if paths
      (run repository '("add" "-u" "--pathspec-from-file=-" "--pathspec-file-nul") (paths-input paths))
      (run repository '("add" "-u" ".")))
  (void))

(define (stage-all repository paths)
  (check-repository 'git:stage-all repository)
  (when paths (check-paths 'git:stage-all paths))
  (if paths
      (run repository '("add" "--all" "--pathspec-from-file=-" "--pathspec-file-nul") (paths-input paths))
      (run repository '("add" "--all" ".")))
  (void))

(define (unstage repository paths)
  (check-repository 'git:unstage repository)
  (when paths (check-paths 'git:unstage paths))
  (cond
    [(first-commit? repository)
     (if paths
         (run repository '("rm" "--cached" "-q" "-r" "--pathspec-from-file=-" "--pathspec-file-nul") (paths-input paths))
         (run repository '("rm" "--cached" "-q" "-r" "--" ".")))]
    [paths (run repository '("reset" "-q" "HEAD" "--pathspec-from-file=-" "--pathspec-file-nul") (paths-input paths))]
    [else (run repository '("reset" "-q" "HEAD" "--"))])
  (void))

(define (restore-from-index repository paths)
  (check-repository 'git:restore-from-index repository)
  (check-paths 'git:restore-from-index paths)
  (run repository '("checkout" "--pathspec-from-file=-" "--pathspec-file-nul") (paths-input paths))
  (void))

(define (restore-from-head repository paths)
  (check-repository 'git:restore-from-head repository)
  (check-paths 'git:restore-from-head paths)
  (run repository '("checkout" "HEAD" "--pathspec-from-file=-" "--pathspec-file-nul") (paths-input paths))
  (void))

(define (apply repository patch arguments)
  (check-repository 'git:apply repository)
  (unless (bytevector? patch)
    (assertion-violation 'git:apply "not a bytevector" patch))
  (check-arguments 'git:apply arguments)
  (run repository (append '("apply" "-p1" "--whitespace=nowarn") arguments '("-")) patch)
  (void))

(define (config repository key)
  (check-repository 'git:config repository)
  (unless (string? key)
    (assertion-violation 'git:config "not a string" key))
  (let-values ([(status out err) (call-git (vector-ref repository 1) (list "config" "--get" key) #f)])
    (and (eqv? status 0)
         (let ([ls (lines out)]) (and (pair? ls) (car ls))))))

(define (set-config! repository key value)
  (check-repository 'git:set-config! repository)
  (unless (string? key)
    (assertion-violation 'git:set-config! "not a string" key))
  (unless (or (not value) (string? value))
    (assertion-violation 'git:set-config! "not a string or #f" value))
  (cond
    [value (run repository (list "config" key value))]
    [(config repository key) (run repository (list "config" "--unset" key))])
  (void))

(define (remotes repository)
  (check-repository 'git:remotes repository)
  (filter (lambda (l) (not (string=? l ""))) (lines (query repository '("remote")))))

(define (remote-branches repository)
  (check-repository 'git:remote-branches repository)
  (fold-right
    (lambda (line acc)
      (let ([fields (split-bytes (string->utf8 line) 0)])
        (if (or (null? fields) (pair? (cdr fields))) acc (cons (text (car fields)) acc))))
    '()
    (filter (lambda (l) (not (string=? l "")))
            (lines (query repository '("for-each-ref" "--format=%(refname:short)%00%(symref)" "refs/remotes"))))))

(define (upstream repository branch)
  (check-repository 'git:upstream repository)
  (unless (string? branch)
    (assertion-violation 'git:upstream "not a string" branch))
  (let-values ([(status out err)
                (call-git (vector-ref repository 1)
                          (list "rev-parse" "--abbrev-ref" "--symbolic-full-name" (string-append branch "@{upstream}")) #f)])
    (and (eqv? status 0)
         (let ([ls (lines out)]) (and (pair? ls) (car ls))))))

(define (push-remote repository branch)
  (check-repository 'git:push-remote repository)
  (unless (string? branch)
    (assertion-violation 'git:push-remote "not a string" branch))
  (or (config repository (string-append "branch." branch ".pushRemote"))
      (config repository "remote.pushDefault")))

(define (current-remote repository)
  (check-repository 'git:current-remote repository)
  (let* ([remote-names (remotes repository)] [branch (status-branch (status repository))]
         [from-upstream (and branch (config repository (string-append "branch." branch ".remote")))])
    (cond
      [(and from-upstream (member from-upstream remote-names)) from-upstream]
      [(and (pair? remote-names) (null? (cdr remote-names))) (car remote-names)]
      [(member "upstream" remote-names) "upstream"]
      [(member "origin" remote-names) "origin"]
      [else #f])))

(define (user repository)
  (check-repository 'git:user repository)
  (values (config repository "user.name") (config repository "user.email")))

(define (%check-string who v)
  (unless (string? v)
    (assertion-violation who "not a string" v)))

(define (%without-prefix s prefix)
  (if (starts-with? s prefix) (substring s (string-length prefix) (string-length s)) s))

;; for-each-ref's track field reads "[ahead 1, behind 2]", "[gone]" or
;; nothing.
(define (%track-counts track)
  (define (count-after word)
    (let ([at (let loop ([i 0])
                (cond
                  [(fx> (fx+ i (string-length word)) (string-length track)) #f]
                  [(string=? word (substring track i (fx+ i (string-length word)))) (fx+ i (string-length word))]
                  [else (loop (fx+ i 1))]))])
      (if at
          (let loop ([end at])
            (if (and (fx< end (string-length track)) (char-numeric? (string-ref track end)))
                (loop (fx+ end 1))
                (string->number (substring track at end))))
          0)))
  (values (string=? track "[gone]") (count-after "ahead ") (count-after "behind ")))

(define branches
  (case-lambda
    [(repository namespace) (branches repository namespace '())]
    [(repository namespace arguments)
     (check-repository 'git:branches repository)
     (%check-string 'git:branches namespace)
     (check-arguments 'git:branches arguments)
     (let ([prefix (with-slash namespace)])
       (map (lambda (line)
              (let* ([fields (map text (split-bytes (string->utf8 line) 0))]
                     [field (lambda (i) (if (fx< i (length fields)) (list-ref fields i) ""))]
                     [full (field 0)] [symref (field 4)])
                (let-values ([(gone? ahead behind) (%track-counts (field 3))])
                  (%make-branch (%without-prefix full prefix) full (string=? (field 1) "*")
                                (cond
                                  [(not (string=? symref "")) (%without-prefix symref "refs/remotes/")]
                                  [(string=? (field 2) "") #f]
                                  [else (field 2)])
                                gone? ahead behind (field 5) (not (string=? symref ""))))))
            (filter (lambda (l) (not (string=? l "")))
                    (lines (query repository
                                  (append '("for-each-ref" "--format=%(refname)%00%(HEAD)%00%(upstream:short)%00%(upstream:track)%00%(symref)%00%(subject)")
                                          arguments (list namespace)))))))]))

(define (branch-name branch) ((%checked 'git:branch-name branch? "not a branch" %branch-name) branch))

(define (branch-full-name branch) ((%checked 'git:branch-full-name branch? "not a branch" %branch-full-name) branch))

(define (branch-current? branch) ((%checked 'git:branch-current? branch? "not a branch" %branch-current?) branch))

(define (branch-upstream branch) ((%checked 'git:branch-upstream branch? "not a branch" %branch-upstream) branch))

(define (branch-gone? branch) ((%checked 'git:branch-gone? branch? "not a branch" %branch-gone?) branch))

(define (branch-ahead branch) ((%checked 'git:branch-ahead branch? "not a branch" %branch-ahead) branch))

(define (branch-behind branch) ((%checked 'git:branch-behind branch? "not a branch" %branch-behind) branch))

(define (branch-subject branch) ((%checked 'git:branch-subject branch? "not a branch" %branch-subject) branch))

(define (branch-symbolic? branch) ((%checked 'git:branch-symbolic? branch? "not a branch" %branch-symbolic?) branch))

(define (tags repository)
  (check-repository 'git:tags repository)
  (map (lambda (line)
         (let ([fields (map text (split-bytes (string->utf8 line) 0))])
           (%make-tag (car fields) (if (fx> (length fields) 2) (list-ref fields 2) "") (string=? (cadr fields) "tag"))))
       (filter (lambda (l) (not (string=? l "")))
               (lines (query repository '("for-each-ref" "--format=%(refname:strip=2)%00%(objecttype)%00%(contents:subject)" "refs/tags"))))))

(define (tag-name tag) ((%checked 'git:tag-name tag? "not a tag" %tag-name) tag))

(define (tag-subject tag) ((%checked 'git:tag-subject tag? "not a tag" %tag-subject) tag))

(define (tag-annotated? tag) ((%checked 'git:tag-annotated? tag? "not a tag" %tag-annotated?) tag))

(define (tag-details repository tag)
  (check-repository 'git:tag-details repository)
  (%check-string 'git:tag-details tag)
  (let ([fields (split-bytes (query repository (list "for-each-ref" "--format=%(objecttype)%00%(taggername) %(taggeremail)%00%(taggerdate)%00%(contents)"
                                                     (string-append "refs/tags/" tag)))
                             0)])
    (and (pair? fields) (string=? (text (car fields)) "tag")
         (%make-tag-details (text (list-ref fields 1)) (text (list-ref fields 2))
                            (%without-final-newlines (text (list-ref fields 3)))))))

(define (tag-details-tagger details) ((%checked 'git:tag-details-tagger tag-details? "not a tag's details" %tag-details-tagger) details))

(define (tag-details-date details) ((%checked 'git:tag-details-date tag-details? "not a tag's details" %tag-details-date) details))

(define (tag-details-message details) ((%checked 'git:tag-details-message tag-details? "not a tag's details" %tag-details-message) details))

(define (previous-branch repository)
  (check-repository 'git:previous-branch repository)
  (let-values ([(status out err) (call-git (vector-ref repository 1) '("rev-parse" "--symbolic-full-name" "@{-1}") #f)])
    (and (eqv? status 0)
         (let ([ls (lines out)])
           (and (pair? ls) (starts-with? (car ls) "refs/heads/") (%without-prefix (car ls) "refs/heads/"))))))

(define (merged? repository branch target)
  (check-repository 'git:merged? repository)
  (%check-string 'git:merged? branch)
  (%check-string 'git:merged? target)
  (let-values ([(status out err) (call-git (vector-ref repository 1) (list "merge-base" "--is-ancestor" branch target) #f)])
    (case status
      [(0) #t]
      [(1) #f]
      [else (raise (failure-condition (%make-command repository (list "merge-base" "--is-ancestor" branch target) status (list err out) (list out) #f #f #f)))])))

(define (config-all repository key)
  (check-repository 'git:config-all repository)
  (%check-string 'git:config-all key)
  (let-values ([(status out err) (call-git (vector-ref repository 1) (list "config" "--get-all" key) #f)])
    (if (eqv? status 0) (filter (lambda (l) (not (string=? l ""))) (lines out)) '())))

(define (output-lines bytes)
  (unless (bytevector? bytes)
    (assertion-violation 'git:output-lines "not a bytevector" bytes))
  (filter (lambda (l) (not (string=? l ""))) (lines bytes)))

(define ls-remote
  (case-lambda
    [(repository remote patterns) (ls-remote repository remote patterns #f #f %ignore-command)]
    [(repository remote patterns options) (ls-remote repository remote patterns options #f %ignore-command)]
    [(repository remote patterns options wrapper) (ls-remote repository remote patterns options wrapper %ignore-command)]
    [(repository remote patterns options wrapper on-end)
     (check-repository 'git:ls-remote repository)
     (%check-string 'git:ls-remote remote)
     (check-arguments 'git:ls-remote patterns)
     (map (lambda (line)
            (let ([tab (let loop ([i 0]) (if (char=? (string-ref line i) #\tab) i (loop (fx+ i 1))))])
              (cons (substring line (fx+ tab 1) (string-length line)) (substring line 0 tab))))
          (filter (lambda (l) (not (string=? l "")))
                  (lines (run repository (append (list "ls-remote" remote) patterns) #f options wrapper on-end))))]))

(define (file-states repository paths)
  (check-repository 'git:file-states repository)
  (unless (and (list? paths) (for-all string? paths))
    (assertion-violation 'git:file-states "not a list of strings" paths))
  (if (null? paths)
      '()
      (let ([changed (status-of (query repository (append '("status" "--porcelain=v2" "-z" "--untracked-files=no" "--") paths)) '())]
            [tracked (map text (split-bytes (query repository (append '("ls-files" "-z" "--") paths)) 0))])
        (map (lambda (path)
               (cons path
                     (let ([entry (find (lambda (e) (string=? path (text (%entry-path-bytes e)))) (%status-entries changed))])
                       (cond
                         [entry
                          (let ([index (%entry-index entry)] [worktree (%entry-worktree entry)])
                            (cond
                              [(eq? index 'unmerged) 'conflict]
                              [(eq? index 'added) 'added]
                              [(eq? index 'deleted) 'removed]
                              [(eq? worktree 'deleted) 'missing]
                              [(eq? worktree 'added) 'added]
                              [else 'modified]))]
                         [(member path tracked) 'up-to-date]
                         [else #f]))))
             paths))))

;; Each stash commit is made from a tree written from an index of its own,
;; as git stash does, so the user's index is never written. The file is
;; taken out once the task is done with it, and not at each pause.
(define (%with-temporary-index repository tree body)
  (let* ([file (format "~aindex.tuna.~a" (vector-ref repository 2) (random 1000000000))]
         [options (processes:options [environment (list (cons "GIT_INDEX_FILE" file))])]
         [t (current-task)])
    (dynamic-wind
      void
      (lambda ()
        (when tree (run repository (list "read-tree" "-m" tree) #f options))
        (body options))
      (lambda ()
        (unless (memq (task-state t) '(paused woken))
          (when (file-exists? file) (delete-file file)))))))

(define (%line-of bytes) (let ([ls (lines bytes)]) (if (pair? ls) (car ls) "")))

(define (%commit-tree repository message tree parents options)
  (%line-of (run repository (append '("commit-tree" "--no-gpg-sign" "-m") (list message)
                                    (fold-right (lambda (p acc) (cons* "-p" p acc)) '() parents)
                                    (list tree))
                 #f options)))

(define (%write-tree repository options) (%line-of (run repository '("write-tree") #f options)))

(define (%changed? repository arguments)
  (let-values ([(status out err) (call-git (vector-ref repository 1) arguments #f)])
    (eqv? status 1)))

(define (%untracked-paths repository ignored?)
  (split-bytes (query repository (append '("ls-files" "--others" "-z") (if ignored? '() '("--exclude-standard")))) 0))

(define (stash-create repository message part including)
  (check-repository 'git:stash-create repository)
  (%check-string 'git:stash-create message)
  (unless (memq part (enum-set->list (enum-set-universe (%stash-parts))))
    (assertion-violation 'git:stash-create "not a git:stash-part" part))
  (unless (memq including (enum-set->list (enum-set-universe (%stash-includings))))
    (assertion-violation 'git:stash-create "not a git:stash-including" including))
  (when (first-commit? repository)
    (error 'git:stash-create "You do not have the initial commit yet"))
  (let* ([index? (memq part '(both index))] [worktree? (memq part '(both worktree))]
         [untracked (if (eq? including 'tracked) '() (%untracked-paths repository (eq? including 'ignored)))])
    (and (or (and index? (%changed? repository '("diff" "--cached" "--quiet")))
             (and worktree? (%changed? repository '("diff" "--quiet")))
             (pair? untracked))
         (let* ([branch (status-branch (status repository))]
                [summary (string-append (or branch "(no branch)") ": " (%line-of (query repository '("log" "-1" "--format=%h %s"))))]
                [head (if index?
                          "HEAD"
                          (%commit-tree repository "pre-stash index" (%line-of (run repository '("write-tree"))) '("HEAD") #f))]
                [index-commit (%commit-tree repository (string-append "index on " summary) (%line-of (run repository '("write-tree"))) (list head) #f)]
                [untracked-commit
                 (and (pair? untracked)
                      (%with-temporary-index repository #f
                        (lambda (options)
                          (run repository '("update-index" "--add" "-z" "--stdin") (paths-input untracked) options)
                          (%commit-tree repository (string-append "untracked files on " summary) (%write-tree repository options) '() options))))])
           (%with-temporary-index repository index-commit
             (lambda (options)
               (when worktree?
                 (let ([changed (split-bytes (query repository (list "diff" "-z" "--name-only" head "--")) 0)])
                   (unless (null? changed)
                     (run repository '("update-index" "--add" "--remove" "-z" "--stdin") (paths-input changed) options))))
               (%commit-tree repository message (%write-tree repository options)
                             (if untracked-commit (list head index-commit untracked-commit) (list head index-commit))
                             options)))))))

(define (stash-store repository commit message)
  (check-repository 'git:stash-store repository)
  (%check-string 'git:stash-store commit)
  (%check-string 'git:stash-store message)
  (let ([old (let-values ([(status out err) (call-git (vector-ref repository 1) '("rev-parse" "--verify" "-q" "refs/stash") #f)])
               (if (eqv? status 0) (%line-of out) ""))])
    (run repository (list "update-ref" "--create-reflog" "-m" message "refs/stash" commit old))
    (void)))

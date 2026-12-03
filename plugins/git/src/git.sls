#!tuna
(import (processes) (diff) (hooks) (options))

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

(define-record-type (%command %make-command %command?)
  (sealed #t)
  (fields repository arguments (mutable exit) (mutable parts) (mutable out-parts) (mutable canceled?)
          (mutable process) (mutable stopped?) line folder))

;; Each repository's commands run one at a time, in the order called,
;; since git's index admits one writer.
(define-record-type (%state %make-state %state?)
  (sealed #t)
  (fields (mutable log) (mutable queue) (mutable running)))

(define %states (make-hashtable string-hash string=?))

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
  (fields name short-name refs subject parents author author-time committer committer-time signature))

(define-record-type (%log-entry %make-log-entry log-entry?)
  (sealed #t)
  (fields commit header files))

(define-record-type (%reflog-entry %make-reflog-entry reflog-entry?)
  (sealed #t)
  (fields name author time index subject))

(define-record-type (%cherry %make-cherry cherry?)
  (sealed #t)
  (fields equivalent? name subject author time))

(define-record-type (%stash %make-stash stash?)
  (sealed #t)
  (fields name subject time))

(define-record-type (%ref-facts %make-ref-facts ref-facts?)
  (sealed #t)
  (fields targets upstreams push-branches symbolic tags current))

(define-record-type (%details %make-details details?)
  (sealed #t)
  (fields name short-name refs author author-date committer committer-date parents message))

(define-record-type (%related %make-related related?)
  (sealed #t)
  (fields merged contained follows precedes))

(define-enumeration branch-scope (local all mixed) %branch-scopes)

(define-record-type (%branch %make-branch branch?)
  (sealed #t)
  (fields name full-name current? upstream gone? ahead behind subject symbolic? committer committer-time))

(define-record-type (%tag %make-tag tag?)
  (sealed #t)
  (fields name subject annotated? committer committer-time))

(define-record-type (%tag-details %make-tag-details tag-details?)
  (sealed #t)
  (fields tagger date message))

(define-enumeration file-state (up-to-date modified added conflict removed missing renamed type-changed untracked ignored)
  %file-states)

(define-record-type (%blame %make-blame blame?)
  (sealed #t)
  (fields chunks commits))

(define-record-type (%blame-chunk %make-blame-chunk blame-chunk?)
  (sealed #t)
  (fields commit original-line final-line count path previous-commit previous-path))

(define-record-type (%blame-commit %make-blame-commit blame-commit?)
  (sealed #t)
  (fields author author-time committer committer-time summary))

(define-enumeration stash-part (both index worktree) %stash-parts)

(define-enumeration stash-including (tracked untracked ignored) %stash-includings)

(module %internals
  (check-repository check-arguments check-paths check-start-options repository-vector call-git logged-command start-command
   launch-command!
   failure-condition summary-of output-of bytes-join split-bytes lines text with-slash
   status-of untracked-of commit-format commit-of commits-of refs-of words starts-with? first-commit? paths-input stop-command!
   state-of log-of call-git-with log-failed! environment-with log!)

  (define (repository-vector root git-folder) (vector 'git-repository root git-folder))

  (define (check-repository who v)
    (unless (and (vector? v) (fx= (vector-length v) 3) (eq? (vector-ref v 0) 'git-repository))
      (assertion-violation who "not a repository" v)))

  (define (check-arguments who v)
    (unless (and (list? v) (for-all string? v))
      (assertion-violation who "not a list of strings" v)))

  ;; git runs in the repository's root with its own streams, so a caller
  ;; may add to its environment and say whether a quit asks about it only.
  (define (check-start-options who options wrapper)
    (unless (or (not wrapper) (procedure? wrapper))
      (assertion-violation who "not a procedure or #f" wrapper))
    (when options
      (unless (processes:options? options)
        (assertion-violation who "not processes:options" options))
      (when (or (processes:options-directory options) (processes:options-terminal options)
                (processes:options-separate-stderr options))
        (assertion-violation who (format "~a takes an environment and query-on-exit only" who) options))))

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
  (define (call-git root arguments input) (call-git-with root (global-arguments) arguments input))

  (define (call-git-with root globals arguments input)
    (let-values ([(status out err)
                  (processes:run (program) (append '("--no-optional-locks") globals arguments) input
                    (processes:options [directory root] [environment (environment)] [separate-stderr #t]))])
      (values status out err)))

  (define (state-of repository)
    (let ([root (vector-ref repository 1)])
      (or (hashtable-ref %states root #f)
          (let ([s (%make-state '() '() #f)])
            (hashtable-set! %states root s)
            s))))

  (define (log-of repository) (%state-log (state-of repository)))

  (define (log! state command)
    (let* ([log (append (%state-log state) (list command))]
           [extra (fx- (length log) (command-log-size))])
      (%state-log-set! state (if (fx> extra 0) (list-tail log extra) log))))

  (define (updated command) (command-updated (%command-repository command) command))

  ;; A failed read a buffer shows goes in the log, as a command does, so
  ;; its whole output can be read there.
  (define (log-failed! command)
    (log! (state-of (%command-repository command)) command)
    (updated command))

  (define (start-next! state)
    (when (and (not (%state-running state)) (pair? (%state-queue state)))
      (let ([entry (car (%state-queue state))])
        (%state-queue-set! state (cdr (%state-queue state)))
        (%state-running-set! state (car entry))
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
    (when (eq? (%state-running state) command)
      (%state-running-set! state #f))
    (updated command)
    (on-end command)
    (command-ended (%command-repository command) command)
    (start-next! state))

  (define (enqueue! command starter)
    (let ([state (state-of (%command-repository command))])
      (log! state command)
      (%state-queue-set! state (append (%state-queue state) (list (cons command starter))))
      (updated command)
      (start-next! state)))

  ;; A command keeps standard output apart from standard error, which
  ;; joins the log only, so git:run returns what git printed alone.
  (define (start-command repository arguments input extra-environment query? wrapper on-end)
    (launch-command! (%make-command repository arguments #f '() '() #f #f #f #f "")
                     (lambda () (cons (program) (append (global-arguments) arguments)))
                     (vector-ref repository 1) input extra-environment query? wrapper on-end))

  (define (launch-command! command program-line folder input extra-environment query? wrapper on-end)
    (let ([repository (%command-repository command)])
      (enqueue! command
        (lambda ()
          (let ([state (state-of repository)])
            (if (%command-stopped? command)
                (end! state command -1 on-end)
                (let* ([log-output (lambda (bytes end) (note-output! command bytes #t))]
                       [log-errors (lambda (bytes end) (note-output! command bytes #f))]
                       [process
                        (guard (c [(not (cancelled? c)) (end! state command c on-end) #f])
                          (let ([line (program-line)])
                            (processes:start (car line) (cdr line)
                              (if wrapper (wrapper log-output) log-output)
                              (lambda (status) (end! state command status on-end))
                              (processes:options [directory folder] [environment (environment-with extra-environment)] [query-on-exit query?])
                              (if wrapper (wrapper log-errors) log-errors))))])
                  (when process
                    (%command-process-set! command process)
                    (updated command)
                    (if input (processes:send! process input))
                    (processes:close-input! process)))))))
      command))

  (define (logged-command repository arguments input extra-environment wrapper on-end)
    (suspend
      (lambda (resume)
        (start-command repository arguments input extra-environment #f wrapper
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

  (define commit-format "%H%x00%h%x00%D%x00%P%x00%aN%x00%at%x00%cN%x00%ct%x00%G?%x00%s")

  (define (words s)
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(fx= i (string-length s)) (reverse (if (fx< start i) (cons (substring s start i) acc) acc))]
        [(char=? (string-ref s i) #\space) (loop (fx+ i 1) (fx+ i 1) (if (fx< start i) (cons (substring s start i) acc) acc))]
        [else (loop (fx+ i 1) start acc)])))

  (define (commit-of fields)
    (let ([field (lambda (i) (if (fx< i (length fields)) (text (list-ref fields i)) ""))])
      (%make-commit (field 0) (field 1) (refs-of (field 2)) (field 9) (words (field 3)) (field 4)
                    (or (string->number (field 5)) 0) (field 6) (or (string->number (field 7)) 0)
                    (let ([g (field 8)]) (and (not (string=? g "")) (string-ref g 0))))))

  (define (commits-of output)
    (map (lambda (line) (commit-of (split-bytes (string->utf8 line) 0)))
         (filter (lambda (l) (not (string=? l ""))) (lines output))))

  ;; Decorations are read with --decorate=full, so every name is a full
  ;; ref, and HEAD alone is a detached HEAD.
  (define (refs-of decoration)
    (let loop ([i 0] [start 0] [acc '()])
      (define (piece) (substring decoration start i))
      (define (ref s)
        (cond
          [(starts-with? s "HEAD -> ") (substring s 8 (string-length s))]
          [(starts-with? s "tag: ") (substring s 5 (string-length s))]
          [else s]))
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
  ;; A folder removed while git starts in it is no repository either.
  (and (file-directory? folder)
       (let-values ([(status out err) (guard (c [(and (error? c) (not (file-directory? folder))) (values #f #f #f)])
                                        (call-git folder '("rev-parse" "--show-toplevel" "--absolute-git-dir") #f))])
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
           (let ([command (%make-command repository arguments status (list err out) (list out) #f #f #f #f "")])
             (raise (failure-condition command)))))]))

;; For a command whose output counts whatever its exit, as Magit's
;; magit-git-insert reads it.
(define try-query
  (case-lambda
    [(repository arguments) (try-query repository arguments #f)]
    [(repository arguments input)
     (check-repository 'git:try-query repository)
     (check-arguments 'git:try-query arguments)
     (%check-input 'git:try-query input)
     (let-values ([(status out err) (call-git (vector-ref repository 1) arguments input)])
       (values status out))]))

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
                    (or (not options) (processes:options-query-on-exit options))
                    wrapper on-end)]))

(define start-line
  (case-lambda
    [(repository line folder shell on-end) (start-line repository line folder shell on-end #f #f)]
    [(repository line folder shell on-end options) (start-line repository line folder shell on-end options #f)]
    [(repository line folder shell on-end options wrapper)
     (check-repository 'git:start-line repository)
     (unless (string? line)
       (assertion-violation 'git:start-line "not a string" line))
     (unless (and (string? folder) (fx> (string-length folder) 0) (char=? (string-ref folder 0) #\/))
       (assertion-violation 'git:start-line "not an absolute path" folder))
     (unless (and (list? shell) (pair? shell) (for-all string? shell))
       (assertion-violation 'git:start-line "not a program and its switches" shell))
     (unless (procedure? on-end)
       (assertion-violation 'git:start-line "not a procedure" on-end))
     (check-start-options 'git:start-line options wrapper)
     (let ([root (vector-ref repository 1)] [folder (with-slash folder)])
       (unless (starts-with? folder root)
         (error 'git:start-line (string-append folder " is not inside the repository")))
       (launch-command! (%make-command repository '() #f '() '() #f #f #f line (substring folder (string-length root) (string-length folder)))
                        (lambda () (append shell (list line)))
                        folder #f
                        (append (or (and options (processes:options-environment options)) '()) '(("GIT_PAGER" . "cat")))
                        (or (not options) (processes:options-query-on-exit options))
                        wrapper on-end))]))

(define (init folder)
  (unless (and (string? folder) (fx> (string-length folder) 0) (char=? (string-ref folder 0) #\/))
    (assertion-violation 'git:init "not an absolute path" folder))
  (let-values ([(status out err) (call-git "/" (list "init" "--" folder) #f)])
    (let ([repository (find-repository folder)])
      (unless (and (eqv? status 0) repository)
        (raise (failure-condition (%make-command (repository-vector (with-slash folder) "") '("init") status (list err out) (list out) #f #f #f #f ""))))
      (let ([command (%make-command repository '("init") status (list err out) (list out) #f #f #f #f "")])
        (let ([state (state-of repository)])
          (%state-log-set! state (append (%state-log state) (list command))))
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

(define (command-line command)
  (unless (command? command)
    (assertion-violation 'git:command-line "not a command" command))
  (%command-line command))

(define (command-folder command)
  (unless (command? command)
    (assertion-violation 'git:command-folder "not a command" command))
  (%command-folder command))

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
  (%state-running (state-of repository)))

(define (queued? repository)
  (check-repository 'git:queued? repository)
  (let ([state (state-of repository)])
    (or (and (%state-running state) #t) (pair? (%state-queue state)))))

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
  (let* ([fields (split-bytes (query repository (list "show" "-s" "--decorate=full" "--format=%H%x00%h%x00%D%x00%an <%ae>%x00%ad%x00%cn <%ce>%x00%cd%x00%P%x00%B"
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
                       (commits-of (query repository (append (list "log" "--no-walk=unsorted" "--decorate=full" (string-append "--format=" (%without-signature commit-format)))
                                                             parents '("--")))))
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
           (append (list "log" "--decorate=full" (string-append "--format=" (%without-signature commit-format)))
                   (if count (list "-n" (number->string count)) '())
                   (list range "--")))))

;; %G? asks gpg about every commit, so only a caller that shows
;; signatures reads it.
(define (%without-signature format)
  (let loop ([i 0])
    (if (string=? (substring format i (fx+ i 3)) "%G?")
        (string-append (substring format 0 i) (substring format (fx+ i 3) (string-length format)))
        (loop (fx+ i 1)))))

(define (commit-name commit)
  ((%checked 'git:commit-name commit? "not a commit" %commit-name) commit))

(define (commit-short-name commit)
  ((%checked 'git:commit-short-name commit? "not a commit" %commit-short-name) commit))

(define (commit-subject commit)
  ((%checked 'git:commit-subject commit? "not a commit" %commit-subject) commit))

(define (commit-parents commit)
  ((%checked 'git:commit-parents commit? "not a commit" %commit-parents) commit))

(define (commit-author commit)
  ((%checked 'git:commit-author commit? "not a commit" %commit-author) commit))

(define (commit-author-time commit)
  ((%checked 'git:commit-author-time commit? "not a commit" %commit-author-time) commit))

(define (commit-committer commit)
  ((%checked 'git:commit-committer commit? "not a commit" %commit-committer) commit))

(define (commit-committer-time commit)
  ((%checked 'git:commit-committer-time commit? "not a commit" %commit-committer-time) commit))

(define (commit-signature commit)
  ((%checked 'git:commit-signature commit? "not a commit" %commit-signature) commit))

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
         (let* ([fields (map text (split-bytes (string->utf8 line) 0))]
                [field (lambda (i) (if (fx< i (length fields)) (list-ref fields i) ""))])
           (%make-stash (field 0) (field 2) (or (string->number (field 1)) 0))))
       (filter (lambda (l) (not (string=? l "")))
               (lines (guard (c [(and (failed-condition? c) (not (%stash-ref? repository))) #vu8()])
                        (query repository '("stash" "list" "--format=%gd%x00%at%x00%gs")))))))

;; git stash list reads refs/stash after it has checked that it exists,
;; so a drop between the two fails the list, which is then empty.
(define (%stash-ref? repository)
  (let-values ([(status out err) (call-git (vector-ref repository 1) '("rev-parse" "--verify" "-q" "refs/stash") #f)])
    (eqv? status 0)))

(define (stash-name stash) ((%checked 'git:stash-name stash? "not a stash" %stash-name) stash))

(define (stash-subject stash) ((%checked 'git:stash-subject stash? "not a stash" %stash-subject) stash))

(define (stash-time stash) ((%checked 'git:stash-time stash? "not a stash" %stash-time) stash))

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

(define (global-config key)
  (unless (string? key)
    (assertion-violation 'git:global-config "not a string" key))
  (let-values ([(status out err) (call-git "/" (list "config" "--get" key) #f)])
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
                                gone? ahead behind (field 7) (not (string=? symref "")) (field 5) (or (string->number (field 6)) 0)))))
            (filter (lambda (l) (not (string=? l "")))
                    (lines (query repository
                                  (append '("for-each-ref" "--format=%(refname)%00%(HEAD)%00%(upstream:short)%00%(upstream:track)%00%(symref)%00%(committername)%00%(committerdate:unix)%00%(subject)")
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

(define (branch-committer branch) ((%checked 'git:branch-committer branch? "not a branch" %branch-committer) branch))

(define (branch-committer-time branch) ((%checked 'git:branch-committer-time branch? "not a branch" %branch-committer-time) branch))

(define (tags repository)
  (check-repository 'git:tags repository)
  (map (lambda (line)
         (let* ([fields (map text (split-bytes (string->utf8 line) 0))]
                [field (lambda (i) (if (fx< i (length fields)) (list-ref fields i) ""))])
           (%make-tag (field 0) (field 4) (string=? (field 1) "tag") (field 2) (or (string->number (field 3)) 0))))
       (filter (lambda (l) (not (string=? l "")))
               (lines (query repository '("for-each-ref" "--format=%(refname:strip=2)%00%(objecttype)%00%(*committername)%(committername)%00%(*committerdate:unix)%(committerdate:unix)%00%(contents:subject)" "refs/tags"))))))

(define (tag-name tag) ((%checked 'git:tag-name tag? "not a tag" %tag-name) tag))

(define (tag-subject tag) ((%checked 'git:tag-subject tag? "not a tag" %tag-subject) tag))

(define (tag-annotated? tag) ((%checked 'git:tag-annotated? tag? "not a tag" %tag-annotated?) tag))

(define (tag-committer tag) ((%checked 'git:tag-committer tag? "not a tag" %tag-committer) tag))

(define (tag-committer-time tag) ((%checked 'git:tag-committer-time tag? "not a tag" %tag-committer-time) tag))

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

(define (notes-refs repository)
  (check-repository 'git:notes-refs repository)
  (output-lines (query repository '("for-each-ref" "--format=%(refname)" "refs/notes"))))

;; Read from the HEAD file, so a menu can be drawn for the current
;; branch at once, without a git run a key typed meanwhile would overtake.
(define (head-branch repository)
  (check-repository 'git:head-branch repository)
  (let ([file (string-append (vector-ref repository 2) "HEAD")])
    (and (file-exists? file)
         (let ([line (call-with-input-file file get-line)])
           (and (string? line) (starts-with? line "ref: refs/heads/")
                (substring line 16 (string-length line)))))))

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
      [else (raise (failure-condition (%make-command repository (list "merge-base" "--is-ancestor" branch target) status (list err out) (list out) #f #f #f #f "")))])))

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

(define (quote-pattern s)
  (%check-string 'git:quote-pattern s)
  (list->string (fold-right (lambda (c acc) (if (memv c (string->list ".[]\\()*+?{}|^$")) (cons* #\\ c acc) (cons c acc))) '() (string->list s))))

(define (resolve-commit repository revision)
  (check-repository 'git:resolve-commit repository)
  (%check-revision 'git:resolve-commit revision)
  (let-values ([(status out err) (call-git (vector-ref repository 1) (list "rev-parse" "--verify" "-q" (string-append revision "^{commit}")) #f)])
    (and (eqv? status 0) (%line-of out))))

(define (summary repository revision)
  (check-repository 'git:summary repository)
  (%check-revision 'git:summary revision)
  (let-values ([(status out err) (call-git (vector-ref repository 1) (list "log" "-1" "--format=%s" revision "--") #f)])
    (and (eqv? status 0) (%line-of out))))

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

(define (%check-strings who v)
  (unless (and (list? v) (for-all string? v))
    (assertion-violation who "not a list of strings" v)))

(define (%query-with-globals repository globals arguments input)
  (let-values ([(status out err) (call-git-with (vector-ref repository 1) globals arguments input)])
    (if (eqv? status 0)
        out
        (raise (failure-condition (%make-command repository arguments status (list err out) (list out) #f #f #f #f ""))))))

;; git's apply shadows Scheme's here.
(define (%lines-input names)
  (string->utf8 (fold-right (lambda (n acc) (string-append n "\n" acc)) "" names)))

(define (%index-of bytes byte from)
  (let loop ([i from])
    (cond
      [(fx= i (bytevector-length bytes)) #f]
      [(fx= (bytevector-u8-ref bytes i) byte) i]
      [else (loop (fx+ i 1))])))

(define (%sub-bytes bytes start end)
  (let ([b (make-bytevector (fx- end start))])
    (bytevector-copy! bytes start b 0 (fx- end start))
    b))

;; Each entry starts with a record separator at the start of a line and
;; its fields end at a unit separator: no line of a patch or a diffstat
;; starts with the one, and a subject holds neither.
(define (%log-records output)
  (let ([n (bytevector-length output)])
    (let loop ([i 0] [starts '()])
      (cond
        [(fx= i n)
         (let loop ([starts (reverse starts)] [acc '()])
           (if (null? starts)
               (reverse acc)
               (loop (cdr starts)
                     (cons (%sub-bytes output (fx+ (car starts) 1) (if (pair? (cdr starts)) (cadr starts) n)) acc))))]
        [(and (fx= (bytevector-u8-ref output i) #x1e) (or (fx= i 0) (fx= (bytevector-u8-ref output (fx- i 1)) 10)))
         (loop (fx+ i 1) (cons i starts))]
        [else (loop (fx+ i 1) starts)]))))

;; A commit with no change, as a merge's, has no diff after its fields.
(define (%diff-files bytes)
  (let loop ([i 0])
    (cond
      [(fx= i (bytevector-length bytes)) '()]
      [(fx= (bytevector-u8-ref bytes i) 10) (loop (fx+ i 1))]
      [else (diff:parse (%sub-bytes bytes i (bytevector-length bytes)))])))

(define (log repository revisions arguments files)
  (check-repository 'git:log repository)
  (%check-strings 'git:log revisions)
  (%check-strings 'git:log arguments)
  (%check-strings 'git:log files)
  (let* ([header (find (lambda (a) (starts-with? a "++header=")) arguments)]
         [signature? (member "++signature" arguments)]
         [diffs? (or (member "--patch" arguments) (member "-p" arguments) (member "--stat" arguments))]
         [follow? (member "--follow" arguments)]
         [own (remp (lambda (a) (or (eq? a header) (member a '("++signature" "--patch" "-p" "--stat")))) arguments)]
         [format-argument (string-append "--format=%x1e" (if signature? commit-format (%without-signature commit-format))
                                (if header (string-append "%x00" (substring header 9 (string-length header))) "")
                                "%x1f")]
         [output (guard (c [(failed-condition? c) (log-failed! (failure-command c)) (raise c)])
                   (%query-with-globals repository (remove "--literal-pathspecs" (global-arguments))
                     (append (list "log" format-argument)
                             (if (and (pair? files) (not follow?)) '("--parents") '())
                             (if diffs? '("-p" "--no-ext-diff" "--no-textconv") '())
                             own revisions '("--") files)
                     #f))])
    (map (lambda (record)
           (let* ([end (or (%index-of record #x1f 0) (bytevector-length record))]
                  [fields (split-bytes (%sub-bytes record 0 end) 0)]
                  [after (if (fx< end (bytevector-length record)) (%sub-bytes record (fx+ end 1) (bytevector-length record)) #vu8())])
             (%make-log-entry (commit-of (if (fx> (length fields) 10) (list-head fields 10) fields))
                              (and header (%without-final-newlines (if (fx> (length fields) 10) (text (list-ref fields 10)) "")))
                              (and diffs? (%diff-files after)))))
         (%log-records output))))

(define (log-entry-commit entry) ((%checked 'git:log-entry-commit log-entry? "not a log entry" %log-entry-commit) entry))

(define (log-entry-header entry) ((%checked 'git:log-entry-header log-entry? "not a log entry" %log-entry-header) entry))

(define (log-entry-files entry) ((%checked 'git:log-entry-files log-entry? "not a log entry" %log-entry-files) entry))

(define (real-parents repository names)
  (check-repository 'git:real-parents repository)
  (%check-strings 'git:real-parents names)
  (let ([table (make-hashtable string-hash string=?)])
    (unless (null? names)
      (for-each
        (lambda (line)
          (let ([fields (map text (split-bytes (string->utf8 line) 0))])
            (hashtable-set! table (car fields) (if (pair? (cdr fields)) (words (cadr fields)) '()))))
        (output-lines (query repository '("log" "--no-walk=unsorted" "--stdin" "--format=%H%x00%P")
                             (%lines-input names)))))
    table))

(define (ref-facts repository)
  (check-repository 'git:ref-facts repository)
  (let ([targets (make-hashtable string-hash string=?)] [upstreams (make-hashtable string-hash string=?)]
        [symbolic (make-hashtable string-hash string=?)] [push-branches (make-hashtable string-hash string=?)]
        [current #f] [tag-names '()])
    (for-each
      (lambda (line)
        (let* ([fields (map text (split-bytes (string->utf8 line) 0))]
               [field (lambda (i) (if (fx< i (length fields)) (list-ref fields i) ""))]
               [ref (field 0)])
          (hashtable-set! targets ref (field 3))
          (unless (string=? (field 1) "") (hashtable-set! upstreams ref (field 1)))
          (unless (string=? (field 2) "") (hashtable-set! symbolic ref (field 2)))
          (when (string=? (field 4) "*") (set! current ref))
          (when (starts-with? ref "refs/tags/") (set! tag-names (cons (%without-prefix ref "refs/tags/") tag-names)))))
      (output-lines (query repository '("for-each-ref" "--format=%(refname)%00%(upstream)%00%(symref)%00%(objectname)%00%(HEAD)"))))
    ;; git's own @{push} is the upstream when no push remote is set,
    ;; which Magit does not count as a push branch.
    (let-values ([(status out err)
                  (call-git (vector-ref repository 1) '("config" "-z" "--get-regexp" "^(branch\\..*\\.pushremote|remote\\.pushdefault)$") #f)])
      (let* ([pairs (map (lambda (entry)
                           (let ([newline (%index-of entry 10 0)])
                             (if newline
                                 (cons (text (%sub-bytes entry 0 newline)) (text (%sub-bytes entry (fx+ newline 1) (bytevector-length entry))))
                                 (cons (text entry) ""))))
                         (if (eqv? status 0) (split-bytes out 0) '()))]
             [default (cond [(assoc "remote.pushdefault" pairs) => cdr] [else #f])])
        (vector-for-each
          (lambda (ref)
            (when (starts-with? ref "refs/heads/")
              (let* ([name (%without-prefix ref "refs/heads/")]
                     [own (cond [(assoc (string-append "branch." name ".pushremote") pairs) => cdr] [else #f])]
                     [remote (or own default)])
                (when remote
                  (hashtable-set! push-branches ref (string-append "refs/remotes/" remote "/" name))))))
          (hashtable-keys targets))))
    (%make-ref-facts targets upstreams push-branches symbolic (reverse tag-names) current)))

(define (ref-facts-target facts ref)
  (unless (ref-facts? facts) (assertion-violation 'git:ref-facts-target "not ref facts" facts))
  (hashtable-ref (%ref-facts-targets facts) ref #f))

(define (ref-facts-upstream facts ref)
  (unless (ref-facts? facts) (assertion-violation 'git:ref-facts-upstream "not ref facts" facts))
  (hashtable-ref (%ref-facts-upstreams facts) ref #f))

(define (ref-facts-push-branch facts ref)
  (unless (ref-facts? facts) (assertion-violation 'git:ref-facts-push-branch "not ref facts" facts))
  (hashtable-ref (%ref-facts-push-branches facts) ref #f))

(define (ref-facts-symbolic-target facts ref)
  (unless (ref-facts? facts) (assertion-violation 'git:ref-facts-symbolic-target "not ref facts" facts))
  (hashtable-ref (%ref-facts-symbolic facts) ref #f))

(define (ref-facts-tags facts) ((%checked 'git:ref-facts-tags ref-facts? "not ref facts" %ref-facts-tags) facts))

(define (ref-facts-current facts) ((%checked 'git:ref-facts-current ref-facts? "not ref facts" %ref-facts-current) facts))

(define (reflog repository ref limit)
  (check-repository 'git:reflog repository)
  (%check-string 'git:reflog ref)
  (unless (and (fixnum? limit) (fx> limit 0))
    (assertion-violation 'git:reflog "not a positive count" limit))
  (let loop ([ls (output-lines (query repository (list "reflog" "show" "--format=%h%x00%aN%x00%gd%x00%gs" "--date=raw"
                                                        (string-append "-n" (number->string limit)) ref "--")))]
             [index 0] [acc '()])
    (if (null? ls)
        (reverse acc)
        (let* ([fields (map text (split-bytes (string->utf8 (car ls)) 0))]
               [field (lambda (i) (if (fx< i (length fields)) (list-ref fields i) ""))]
               [selector (field 2)]
               [open (let find ([i 0]) (cond [(fx> (fx+ i 2) (string-length selector)) #f]
                                             [(string=? (substring selector i (fx+ i 2)) "@{") (fx+ i 2)]
                                             [else (find (fx+ i 1))]))]
               [time (and open (string->number (car (words (substring selector open (string-length selector))))))])
          ;; Pruning leaves an entry with no date.
          (loop (cdr ls) (fx+ index 1)
                (if time (cons (%make-reflog-entry (field 0) (field 1) time index (field 3)) acc) acc))))))

(define (reflog-entry-name entry) ((%checked 'git:reflog-entry-name reflog-entry? "not a reflog entry" %reflog-entry-name) entry))

(define (reflog-entry-author entry) ((%checked 'git:reflog-entry-author reflog-entry? "not a reflog entry" %reflog-entry-author) entry))

(define (reflog-entry-time entry) ((%checked 'git:reflog-entry-time reflog-entry? "not a reflog entry" %reflog-entry-time) entry))

(define (reflog-entry-index entry) ((%checked 'git:reflog-entry-index reflog-entry? "not a reflog entry" %reflog-entry-index) entry))

(define (reflog-entry-subject entry) ((%checked 'git:reflog-entry-subject reflog-entry? "not a reflog entry" %reflog-entry-subject) entry))

(define (cherries repository upstream head)
  (check-repository 'git:cherries repository)
  (%check-string 'git:cherries upstream)
  (%check-string 'git:cherries head)
  (let* ([rows (reverse
                 (map (lambda (line)
                        (let* ([space (%index-of (string->utf8 line) 32 2)]
                               [name (substring line 2 (or space (string-length line)))])
                          (list (char=? (string-ref line 0) #\-) name
                                (if space (substring line (fx+ space 1) (string-length line)) ""))))
                      (output-lines (query repository (list "cherry" "-v" "--abbrev" upstream head)))))]
         [margins (if (null? rows)
                      '()
                      (output-lines (query repository '("log" "--no-walk=unsorted" "--stdin" "--format=%aN%x00%ct")
                                           (%lines-input (map cadr rows)))))])
    (map (lambda (row margin)
           (let ([fields (map text (split-bytes (string->utf8 margin) 0))])
             (%make-cherry (car row) (cadr row) (caddr row) (car fields)
                           (or (and (pair? (cdr fields)) (string->number (cadr fields))) 0))))
         rows margins)))

(define (cherry-equivalent? cherry) ((%checked 'git:cherry-equivalent? cherry? "not a cherry" %cherry-equivalent?) cherry))

(define (cherry-name cherry) ((%checked 'git:cherry-name cherry? "not a cherry" %cherry-name) cherry))

(define (cherry-subject cherry) ((%checked 'git:cherry-subject cherry? "not a cherry" %cherry-subject) cherry))

(define (cherry-author cherry) ((%checked 'git:cherry-author cherry? "not a cherry" %cherry-author) cherry))

(define (cherry-time cherry) ((%checked 'git:cherry-time cherry? "not a cherry" %cherry-time) cherry))

(define (%shortstat-counts line)
  (let ([ws (words line)])
    (define (before word)
      (let loop ([ws ws])
        (cond
          [(or (null? ws) (null? (cdr ws))) 0]
          [(starts-with? (cadr ws) word) (or (string->number (car ws)) 0)]
          [else (loop (cdr ws))])))
    (list (before "insertion") (before "deletion") (before "file"))))

(define (shortstats repository names)
  (check-repository 'git:shortstats repository)
  (%check-strings 'git:shortstats names)
  (let ([table (make-hashtable string-hash string=?)])
    (unless (null? names)
      (let loop ([ls (output-lines (query repository (append '("show" "--shortstat" "--format=%x1e%H") names)))] [name #f])
        (unless (null? ls)
          (let ([l (car ls)])
            (cond
              [(and (fx> (string-length l) 0) (char=? (string-ref l 0) #\x1e))
               (let ([n (substring l 1 (string-length l))])
                 (hashtable-set! table n '(0 0 0))
                 (loop (cdr ls) n))]
              [name (hashtable-set! table name (%shortstat-counts l)) (loop (cdr ls) name)]
              [else (loop (cdr ls) name)])))))
    table))

(define (shortlog repository arguments revision)
  (check-repository 'git:shortlog repository)
  (%check-strings 'git:shortlog arguments)
  (%check-string 'git:shortlog revision)
  (utf8->string (query repository (append '("shortlog") arguments (list revision "--")))))

(define (boundary repository revisions files)
  (check-repository 'git:boundary repository)
  (%check-strings 'git:boundary revisions)
  (%check-strings 'git:boundary files)
  (fold-right (lambda (line acc) (if (starts-with? line "-") (cons (substring line 1 (string-length line)) acc) acc))
              '()
              (output-lines (%query-with-globals repository (remove "--literal-pathspecs" (global-arguments))
                              (append '("rev-list" "--boundary") revisions '("--") files) #f))))

;; {index} names the index's version, as Magit's blob buffers name it.
(define (%object-name revision path)
  (string-append (if (string=? revision "{index}") "" revision) ":" path))

(define (%check-object who repository revision path)
  (check-repository who repository)
  (%check-string who revision)
  (%check-string who path))

;; A path a revision does not hold, or a revision that does not exist, as
;; HEAD before the first commit, is no failure: the version is missing.
;; A commit made meanwhile, as git commit after git mv makes, can add the
;; object between the read and the check, so it is read again then.
(define (%object-bytes repository arguments name)
  (define (read-object) (call-git (vector-ref repository 1) arguments #f))
  (define (object-exists?) (let-values ([(status out err) (call-git (vector-ref repository 1) (list "cat-file" "-e" name) #f)]) (eqv? status 0)))
  (let-values ([(status out err) (read-object)])
    (cond
      [(eqv? status 0) out]
      [(not (object-exists?)) #f]
      [else
       (let-values ([(status out err) (read-object)])
         (if (eqv? status 0)
             out
             (raise (failure-condition (%make-command repository arguments status (list err out) (list out) #f #f #f #f "")))))])))

(define (blob repository revision path)
  (%check-object 'git:blob repository revision path)
  (let ([name (%object-name revision path)])
    (%object-bytes repository (list "cat-file" "blob" name) name)))

(define (working-text repository revision path)
  (%check-object 'git:working-text repository revision path)
  (let ([name (%object-name revision path)])
    (%object-bytes repository (list "cat-file" "--filters" name) name)))

(define file-history
  (case-lambda
    [(repository revision path) (file-history repository revision path #f)]
    [(repository revision path count)
     (%check-object 'git:file-history repository revision path)
     (unless (or (not count) (and (fixnum? count) (fx> count 0)))
       (assertion-violation 'git:file-history "not a positive fixnum or #f" count))
     (let loop ([ls (filter (lambda (l) (not (string=? l "")))
                            (lines (query repository (append '("log" "--format=%h" "--name-only" "--follow")
                                                             (if count (list (format "-~a" count)) '())
                                                             (list revision "--" path)))))]
                [acc '()])
       (if (or (null? ls) (null? (cdr ls)))
           (reverse acc)
           (loop (cddr ls) (cons (cons (car ls) (cadr ls)) acc))))]))

(define (%field-value line prefix)
  (and (starts-with? line prefix) (substring line (string-length prefix) (string-length line))))

;; git blame --incremental gives each chunk as its commit, original and
;; final line and count, then the commit's details the first time it
;; names it, then previous and filename; chunks come in the order git
;; finds them.
(define (%blame-of output)
  (let ([commits (make-hashtable string-hash string=?)])
    (let loop ([ls (lines output)] [chunks '()])
      (cond
        [(null? ls)
         (%make-blame (list-sort (lambda (a b) (fx< (%blame-chunk-final-line a) (%blame-chunk-final-line b))) chunks) commits)]
        [(string=? (car ls) "") (loop (cdr ls) chunks)]
        [else
         (let* ([head (words (car ls))]
                [commit (car head)])
           (let fields ([ls (cdr ls)] [author ""] [author-time 0] [committer ""] [committer-time 0] [summary ""]
                        [previous #f] [previous-path #f])
             (let ([line (if (null? ls) "filename " (car ls))])
               (cond
                 [(%field-value line "filename ")
                  => (lambda (path)
                       (unless (hashtable-contains? commits commit)
                         (hashtable-set! commits commit (%make-blame-commit author author-time committer committer-time summary)))
                       (loop (if (null? ls) ls (cdr ls))
                             (cons (%make-blame-chunk commit (string->number (cadr head)) (string->number (caddr head))
                                                      (string->number (cadddr head)) path previous previous-path)
                                   chunks)))]
                 [(%field-value line "author-time ")
                  => (lambda (v) (fields (cdr ls) author (or (string->number v) 0) committer committer-time summary previous previous-path))]
                 [(%field-value line "committer-time ")
                  => (lambda (v) (fields (cdr ls) author author-time committer (or (string->number v) 0) summary previous previous-path))]
                 [(%field-value line "author ")
                  => (lambda (v) (fields (cdr ls) v author-time committer committer-time summary previous previous-path))]
                 [(%field-value line "committer ")
                  => (lambda (v) (fields (cdr ls) author author-time v committer-time summary previous previous-path))]
                 [(%field-value line "summary ")
                  => (lambda (v) (fields (cdr ls) author author-time committer committer-time v previous previous-path))]
                 [(%field-value line "previous ")
                  => (lambda (v)
                       (let ([space (let find ([i 0]) (if (char=? (string-ref v i) #\space) i (find (fx+ i 1))))])
                         (fields (cdr ls) author author-time committer committer-time summary
                                 (substring v 0 space) (substring v (fx+ space 1) (string-length v)))))]
                 [else (fields (cdr ls) author author-time committer committer-time summary previous previous-path)]))))]))))

(define (blame repository path arguments source)
  (check-repository 'git:blame repository)
  (%check-string 'git:blame path)
  (%check-strings 'git:blame arguments)
  (unless (or (string? source) (bytevector? source))
    (assertion-violation 'git:blame "not a revision or bytes" source))
  (let ([arguments (append '("blame" "--incremental") arguments
                           (if (string? source) (list source) '("--contents" "-"))
                           (list "--" path))])
    (%blame-of (guard (c [(failed-condition? c) (log-failed! (failure-command c)) (raise c)])
                 (query repository arguments (and (bytevector? source) source))))))

(define (blame-chunks blame) ((%checked 'git:blame-chunks blame? "not a blame" %blame-chunks) blame))

(define (blame-commit-of blame chunk)
  (unless (blame? blame)
    (assertion-violation 'git:blame-commit-of "not a blame" blame))
  (unless (blame-chunk? chunk)
    (assertion-violation 'git:blame-commit-of "not a blame chunk" chunk))
  (hashtable-ref (%blame-commits blame) (%blame-chunk-commit chunk) #f))

(define (blame-chunk-commit chunk) ((%checked 'git:blame-chunk-commit blame-chunk? "not a blame chunk" %blame-chunk-commit) chunk))

(define (blame-chunk-original-line chunk)
  ((%checked 'git:blame-chunk-original-line blame-chunk? "not a blame chunk" %blame-chunk-original-line) chunk))

(define (blame-chunk-final-line chunk)
  ((%checked 'git:blame-chunk-final-line blame-chunk? "not a blame chunk" %blame-chunk-final-line) chunk))

(define (blame-chunk-count chunk) ((%checked 'git:blame-chunk-count blame-chunk? "not a blame chunk" %blame-chunk-count) chunk))

(define (blame-chunk-path chunk) ((%checked 'git:blame-chunk-path blame-chunk? "not a blame chunk" %blame-chunk-path) chunk))

(define (blame-chunk-previous-commit chunk)
  ((%checked 'git:blame-chunk-previous-commit blame-chunk? "not a blame chunk" %blame-chunk-previous-commit) chunk))

(define (blame-chunk-previous-path chunk)
  ((%checked 'git:blame-chunk-previous-path blame-chunk? "not a blame chunk" %blame-chunk-previous-path) chunk))

(define (blame-commit-author commit) ((%checked 'git:blame-commit-author blame-commit? "not a blame commit" %blame-commit-author) commit))

(define (blame-commit-author-time commit)
  ((%checked 'git:blame-commit-author-time blame-commit? "not a blame commit" %blame-commit-author-time) commit))

(define (blame-commit-committer commit)
  ((%checked 'git:blame-commit-committer blame-commit? "not a blame commit" %blame-commit-committer) commit))

(define (blame-commit-committer-time commit)
  ((%checked 'git:blame-commit-committer-time blame-commit? "not a blame commit" %blame-commit-committer-time) commit))

(define (blame-commit-summary commit) ((%checked 'git:blame-commit-summary blame-commit? "not a blame commit" %blame-commit-summary) commit))

(define zero-commit "0000000000000000000000000000000000000000")

;; A commit a blame names only as another chunk's previous one, as a
;; blame in reverse does, has its details read alone.
(define (blame-commit-at repository revision)
  (check-repository 'git:blame-commit-at repository)
  (%check-string 'git:blame-commit-at revision)
  (let ([fields (split-bytes (query repository (list "log" "-1" "--no-walk" "--format=%an%x00%at%x00%cn%x00%ct%x00%s" revision "--")) 0)])
    (%make-blame-commit (text (list-ref fields 0)) (or (string->number (text (list-ref fields 1))) 0)
                        (text (list-ref fields 2)) (or (string->number (text (list-ref fields 3))) 0)
                        (%without-final-newlines (text (list-ref fields 4))))))

(define (index-entry repository path)
  (check-repository 'git:index-entry repository)
  (%check-string 'git:index-entry path)
  (let ([ls (filter (lambda (l) (not (string=? l ""))) (lines (query repository (list "ls-files" "-s" "--" path))))])
    (and (pair? ls)
         (let ([fields (words (car ls))])
           (cons (car fields) (cadr fields))))))

;; As Magit's magit-update-index: the blob is written with the path's
;; clean filter, and the entry keeps its mode; a path the index does not
;; hold is added as a plain file.
(define (write-index! repository path bytes)
  (check-repository 'git:write-index! repository)
  (%check-string 'git:write-index! path)
  (unless (bytevector? bytes)
    (assertion-violation 'git:write-index! "not a bytevector" bytes))
  (let ([object (%line-of (query repository (list "hash-object" "-w" "--stdin" (string-append "--path=" path)) bytes))]
        [mode (let ([entry (index-entry repository path)]) (if entry (car entry) "100644"))])
    (run repository (list "update-index" "--add" "--cacheinfo" (string-append mode "," object "," path)))
    (void)))

;; Of a path in both areas, a conflict, an addition, a rename and a type
;; change outrank a modification, as VS Code's explorer letters them.
(define (file-states-under repository folder)
  (check-repository 'git:file-states-under repository)
  (%check-string 'git:file-states-under folder)
  (let loop ([tokens (split-bytes (query repository (list "status" "--porcelain=v2" "-z" "--untracked-files=normal"
                                                          "--ignored=matching" "--" (if (string=? folder "") "." folder)))
                                  0)]
             [acc '()])
    (if (null? tokens)
        (reverse acc)
        (let* ([token (car tokens)]
               [kind (if (fx> (bytevector-length token) 1) (integer->char (bytevector-u8-ref token 0)) #\space)])
          (case kind
            [(#\1 #\2 #\u)
             (let* ([x (integer->char (bytevector-u8-ref token 2))] [y (integer->char (bytevector-u8-ref token 3))]
                    [path (text (%sub-bytes token (let skip ([i 0] [spaces 0])
                                                     (if (fx= spaces (case kind [(#\1) 8] [(#\2) 9] [else 10]))
                                                         i
                                                         (skip (fx+ i 1) (if (fx= (bytevector-u8-ref token i) 32) (fx+ spaces 1) spaces))))
                                            (bytevector-length token)))]
                    [state (cond
                             [(char=? kind #\u) 'conflict]
                             [(or (char=? x #\A) (char=? y #\A)) 'added]
                             [(or (char=? x #\R) (char=? y #\R)) 'renamed]
                             [(or (char=? x #\T) (char=? y #\T)) 'type-changed]
                             [else 'modified])])
               (loop (if (char=? kind #\2) (cddr tokens) (cdr tokens)) (cons (cons path state) acc)))]
            [(#\?) (loop (cdr tokens) (cons (cons (text (%sub-bytes token 2 (bytevector-length token))) 'untracked) acc))]
            [(#\!) (loop (cdr tokens) (cons (cons (text (%sub-bytes token 2 (bytevector-length token))) 'ignored) acc))]
            [else (loop (cdr tokens) acc)])))))

(define (tracked-files repository revision)
  (check-repository 'git:tracked-files repository)
  (%check-string 'git:tracked-files revision)
  (map text (split-bytes (if (string=? revision "{index}")
                             (query repository '("ls-files" "-z"))
                             (query repository (list "ls-tree" "-r" "-z" "--name-only" revision)))
                         0)))


;; A step of a todo list, as git-rebase.el reads one. A line that is no
;; step, such as git's help, keeps its text; a step made by code has
;; none and is written in git's own form, "pick HASH # SUBJECT".
(define-record-type (%todo-line %make-todo-line todo-line?)
  (sealed #t)
  (fields action options target trailer comment? text))

(define (%check-todo-parts who action options target trailer)
  (unless (string? action) (assertion-violation who "not a string" action))
  (for-each (lambda (v) (unless (or (not v) (string? v)) (assertion-violation who "not a string or #f" v)))
            (list options target trailer)))

(define (todo-line action options target trailer)
  (%check-todo-parts 'git:todo-line action options target trailer)
  (%make-todo-line action options target trailer #f #f))

(define (commented-todo-line action options target trailer)
  (%check-todo-parts 'git:commented-todo-line action options target trailer)
  (%make-todo-line action options target trailer #t #f))

(define (todo-line-action line) ((%checked 'git:todo-line-action todo-line? "not a todo line" %todo-line-action) line))

(define (todo-line-options line) ((%checked 'git:todo-line-options todo-line? "not a todo line" %todo-line-options) line))

(define (todo-line-target line) ((%checked 'git:todo-line-target todo-line? "not a todo line" %todo-line-target) line))

(define (todo-line-trailer line) ((%checked 'git:todo-line-trailer todo-line? "not a todo line" %todo-line-trailer) line))

(define (todo-line-comment? line) ((%checked 'git:todo-line-comment? todo-line? "not a todo line" %todo-line-comment?) line))

(define %todo-actions
  '(("p" . "pick") ("pick" . "pick") ("r" . "reword") ("reword" . "reword") ("e" . "edit") ("edit" . "edit")
    ("s" . "squash") ("squash" . "squash") ("f" . "fixup") ("fixup" . "fixup") ("d" . "drop") ("drop" . "drop")
    ("x" . "exec") ("exec" . "exec") ("b" . "break") ("break" . "break") ("noop" . "noop")
    ("l" . "label") ("label" . "label") ("t" . "reset") ("reset" . "reset") ("u" . "update-ref") ("update-ref" . "update-ref")
    ("m" . "merge") ("merge" . "merge")))

(define-enumeration todo-kind (commit exec bare label merge) %todo-kinds)

(define (todo-line-kind line)
  (let ([action (todo-line-action line)])
    (cond
      [(not action) #f]
      [(member action '("pick" "reword" "edit" "squash" "fixup" "fixup -c" "fixup -C" "drop")) (todo-kind commit)]
      [(string=? action "exec") (todo-kind exec)]
      [(member action '("break" "noop")) (todo-kind bare)]
      [(string=? action "merge") (todo-kind merge)]
      [else (todo-kind label)])))

(define (%todo-step text comment-char)
  (let* ([n (string-length text)]
         [comment? (and (fx> n 0) (char=? (string-ref text 0) comment-char))]
         [start (if comment? (let skip ([i 1]) (if (and (fx< i n) (char=? (string-ref text i) #\space)) (skip (fx+ i 1)) i)) 0)]
         [body (substring text start n)]
         [space (lambda (s from) (let find ([i from]) (cond [(fx= i (string-length s)) #f] [(char=? (string-ref s i) #\space) i] [else (find (fx+ i 1))])))]
         [word-end (or (space body 0) (string-length body))]
         [action (let ([a (assoc (substring body 0 word-end) %todo-actions)]) (and a (cdr a)))]
         [rest (if (fx< word-end (string-length body)) (substring body (fx+ word-end 1) (string-length body)) #f)]
         [target+trailer
          (lambda (s)
            (and s (fx> (string-length s) 0) (not (char=? (string-ref s 0) #\space))
                 (let ([e (space s 0)])
                   (if e
                       (let ([t (substring s (fx+ e 1) (string-length s))])
                         (list (substring s 0 e) (if (starts-with? t "# ") (substring t 2 (string-length t)) t)))
                       (list s #f)))))]
         [step (lambda (action options parts) (and parts (%make-todo-line action options (car parts) (cadr parts) comment? text)))])
    (cond
      [(not action) #f]
      [(member action '("pick" "reword" "edit" "squash" "drop"))
       (step action #f (target+trailer rest))]
      [(string=? action "fixup")
       (if (and rest (or (starts-with? rest "-C ") (starts-with? rest "-c ")))
           (step (string-append "fixup " (substring rest 0 2)) #f (target+trailer (substring rest 3 (string-length rest))))
           (step action #f (target+trailer rest)))]
      [(string=? action "exec")
       (and rest (%make-todo-line action #f rest #f comment? text))]
      [(member action '("break" "noop"))
       (and (or (not rest) (for-all (lambda (c) (char=? c #\space)) (string->list rest)))
            (%make-todo-line action #f #f #f comment? text))]
      [(string=? action "merge")
       (if (and rest (or (starts-with? rest "-C ") (starts-with? rest "-c ")))
           (let ([e (space rest 3)])
             (and e (step action (substring rest 0 e) (target+trailer (substring rest (fx+ e 1) (string-length rest))))))
           (step action #f (target+trailer rest)))]
      [else (step action #f (target+trailer rest))])))

(define (parse-todo bytes comment-char)
  (unless (bytevector? bytes) (assertion-violation 'git:parse-todo "not a bytevector" bytes))
  (unless (char? comment-char) (assertion-violation 'git:parse-todo "not a character" comment-char))
  (map (lambda (l) (or (%todo-step l comment-char) (%make-todo-line #f #f #f #f #f l)))
       (lines bytes)))

(define (write-todo lines comment-char)
  (unless (and (list? lines) (for-all todo-line? lines)) (assertion-violation 'git:write-todo "not a list of todo lines" lines))
  (unless (char? comment-char) (assertion-violation 'git:write-todo "not a character" comment-char))
  (string->utf8
    (fold-right string-append ""
      (map (lambda (l)
             (string-append
               (or (%todo-line-text l)
                   (let ([kind (todo-line-kind l)])
                     (string-append
                       (if (%todo-line-comment? l) (string comment-char #\space) "")
                       (%todo-line-action l)
                       (if (%todo-line-options l) (string-append " " (%todo-line-options l)) "")
                       (if (%todo-line-target l) (string-append " " (%todo-line-target l)) "")
                       (if (%todo-line-trailer l)
                           (string-append (if (memq kind (list (todo-kind commit) (todo-kind label) (todo-kind merge))) " # " " ") (%todo-line-trailer l))
                           ""))))
               "\n"))
           lines))))

(define-enumeration operation (merge rebase rebase-apply cherry-pick revert am) %operations)

(define-record-type (%sequence %make-sequence sequence?)
  (sealed #t)
  (fields kind heads head-name onto stopped todo done orig-head))

(define (sequence-kind s) ((%checked 'git:sequence-kind sequence? "not a sequence" %sequence-kind) s))

(define (sequence-heads s) ((%checked 'git:sequence-heads sequence? "not a sequence" %sequence-heads) s))

(define (sequence-head-name s) ((%checked 'git:sequence-head-name sequence? "not a sequence" %sequence-head-name) s))

(define (sequence-onto s) ((%checked 'git:sequence-onto sequence? "not a sequence" %sequence-onto) s))

(define (sequence-stopped s) ((%checked 'git:sequence-stopped sequence? "not a sequence" %sequence-stopped) s))

(define (sequence-todo s) ((%checked 'git:sequence-todo sequence? "not a sequence" %sequence-todo) s))

(define (sequence-done s) ((%checked 'git:sequence-done sequence? "not a sequence" %sequence-done) s))

(define (sequence-orig-head s) ((%checked 'git:sequence-orig-head sequence? "not a sequence" %sequence-orig-head) s))

(define (%git-file repository name) (string-append (vector-ref repository 2) name))

;; Git writes and removes these files while it runs, so one may go
;; between finding it and reading it.
(define (%file-bytes path)
  (guard (c [(i/o-file-does-not-exist-error? c) #f])
    (and (file-regular? path)
         (call-with-port (open-file-input-port path) (lambda (p) (let ([b (get-bytevector-all p)]) (if (eof-object? b) #vu8() b)))))))

(define (%file-line repository name)
  (let ([b (%file-bytes (%git-file repository name))])
    (and b (let ([ls (lines b)]) (and (pair? ls) (car ls))))))

(define (comment-char repository)
  (check-repository 'git:comment-char repository)
  (let ([c (config repository "core.commentChar")])
    (if (and c (fx= (string-length c) 1)) (string-ref c 0) #\#)))

;; Read with no process, as a menu that draws from the state must not
;; pause; git's comment lines, whatever their character, read as no
;; step, and commented steps are left out.
(define (%todo-file repository name)
  (let ([b (%file-bytes (%git-file repository name))])
    (if b (filter (lambda (l) (and (todo-line-action l) (not (todo-line-comment? l)))) (parse-todo b #\#)) '())))

;; The apply backend keeps no todo list: its steps are the patches it
;; has not yet applied, each naming its commit on its first line.
(define (%apply-todo repository)
  (let* ([folder (%git-file repository "rebase-apply")]
         [rewritten (let ([b (%file-bytes (string-append folder "/rewritten"))])
                      (if b (map (lambda (l) (let ([w (words l)]) (if (pair? w) (car w) ""))) (lines b)) '()))]
         [stop (%file-line repository "rebase-apply/original-commit")]
         [patches (%patch-files folder)])
    (fold-right
      (lambda (patch acc)
        (let* ([first (let ([b (%file-bytes (string-append folder "/" patch))]) (and b (let ([ls (lines b)]) (and (pair? ls) (car ls)))))]
               [w (if first (words first) '())]
               [hash (and (fx> (length w) 1) (cadr w))])
          (if (and hash (not (member hash rewritten)) (not (equal? hash stop)))
              (cons (%make-todo-line "pick" #f hash #f #f #f) acc)
              acc)))
      '()
      (if (pair? patches) (cdr patches) '()))))

(define (%patch-files folder)
  (list-sort string<? (filter (lambda (f) (and (fx= (string-length f) 4) (for-all char-numeric? (string->list f))))
                              (guard (c [(i/o-error? c) '()]) (directory-list folder)))))

;; A patch git am applies is a mail, whose first line names the commit
;; it was made from; its subject is read from its first 4096 bytes, as
;; Magit reads it.
(define (%am-step folder patch)
  (let* ([b (or (%file-bytes (string-append folder "/" patch)) #vu8())]
         [head (if (fx> (bytevector-length b) 4096) (let ([h (make-bytevector 4096)]) (bytevector-copy! b 0 h 0 4096) h) b)]
         [ls (lines head)]
         [w (if (pair? ls) (words (car ls)) '())]
         [subject (find (lambda (l) (starts-with? l "Subject: ")) ls)])
    (%make-todo-line "pick" #f (and (fx> (length w) 1) (cadr w))
                     (cond [subject (substring subject 9 (string-length subject))] [(pair? ls) (car ls)] [else ""])
                     #f #f)))

(define (%am-sequence repository)
  (let* ([folder (%git-file repository "rebase-apply")]
         [next (or (string->number (or (%file-line repository "rebase-apply/next") "")) 1)]
         [patches (%patch-files folder)]
         [numbered (map (lambda (p) (cons (string->number p) p)) patches)]
         [steps (lambda (keep?) (map (lambda (n) (%am-step folder (cdr n))) (filter (lambda (n) (keep? (car n))) numbered)))]
         [todo (steps (lambda (n) (>= n next)))])
    (%make-sequence (operation am) '() #f #f (and (pair? todo) (todo-line-target (car todo)))
                    todo (steps (lambda (n) (< n next))) (%file-line repository "ORIG_HEAD"))))

(define (sequence-state repository)
  (check-repository 'git:sequence-state repository)
  (let ([exists? (lambda (name) (file-exists? (%git-file repository name)))]
        [line (lambda (name) (%file-line repository name))]
        [sequencer-first (let ([todo (%todo-file repository "sequencer/todo")]) (and (pair? todo) (todo-line-action (car todo))))])
    (cond
      [(file-directory? (%git-file repository "rebase-merge"))
       (%make-sequence (operation rebase) '() (line "rebase-merge/head-name") (line "rebase-merge/onto") (line "rebase-merge/stopped-sha")
                       (%todo-file repository "rebase-merge/git-rebase-todo") (%todo-file repository "rebase-merge/done")
                       (line "rebase-merge/orig-head"))]
      [(exists? "rebase-apply/onto")
       (%make-sequence (operation rebase-apply) '() (line "rebase-apply/head-name") (line "rebase-apply/onto") (line "rebase-apply/original-commit")
                       (%apply-todo repository) '() (line "rebase-apply/orig-head"))]
      [(exists? "rebase-apply/applying") (%am-sequence repository)]
      [(exists? "MERGE_HEAD")
       (%make-sequence (operation merge) (let ([b (%file-bytes (%git-file repository "MERGE_HEAD"))]) (if b (lines b) '()))
                       #f #f #f '() '() (line "ORIG_HEAD"))]
      [(or (exists? "CHERRY_PICK_HEAD") (equal? sequencer-first "pick"))
       (%make-sequence (operation cherry-pick) '() #f (line "sequencer/head") (line "CHERRY_PICK_HEAD")
                       (%todo-file repository "sequencer/todo") '() (line "sequencer/head"))]
      [(or (exists? "REVERT_HEAD") (equal? sequencer-first "revert"))
       (%make-sequence (operation revert) '() #f (line "sequencer/head") (line "REVERT_HEAD")
                       (%todo-file repository "sequencer/todo") '() (line "sequencer/head"))]
      [else #f])))

(define-enumeration conflict-stage (ours theirs merge) %conflict-stages)

;; As Magit's magit-checkout-stage: a side that deleted the file is
;; taken by removing it.
(define (checkout-stage repository path stage)
  (check-repository 'git:checkout-stage repository)
  (%check-string 'git:checkout-stage path)
  (unless (memq stage '(ours theirs merge))
    (assertion-violation 'git:checkout-stage "not a git:conflict-stage" stage))
  (let* ([out (query repository (list "status" "--porcelain=v1" "-z" "--" path))]
         [x (and (fx>= (bytevector-length out) 2) (integer->char (bytevector-u8-ref out 0)))]
         [y (and (fx>= (bytevector-length out) 2) (integer->char (bytevector-u8-ref out 1)))])
    (cond
      [(or (and (eq? stage 'ours) (or (eqv? x #\D) (and (eqv? x #\U) (eqv? y #\A))))
           (and (eq? stage 'theirs) (or (eqv? y #\D) (and (eqv? x #\A) (eqv? y #\U)))))
       (run repository (list "rm" "--" path))]
      [(eq? stage 'merge) (run repository (list "checkout" "--merge" "--" path))]
      [else
       (run repository (list "checkout" (if (eq? stage 'ours) "--ours" "--theirs") "--" path))
       (run repository (list "add" "-u" "--" path))])
    (void)))

(define (merge-tree repository revision)
  (check-repository 'git:merge-tree repository)
  (%check-revision 'git:merge-tree revision)
  ;; merge-tree exits 1 when the merge conflicts, its first line still
  ;; the tree, the conflicted files written with markers.
  (let-values ([(status out err) (call-git (vector-ref repository 1) (list "merge-tree" "--write-tree" "--no-messages" "HEAD" revision) #f)])
    (unless (memv status '(0 1))
      (raise (failure-condition (%make-command repository (list "merge-tree" "--write-tree" "HEAD" revision) status (list err out) (list out) #f #f #f #f ""))))
    (%line-of out)))

(define (reset-worktree repository revision)
  (check-repository 'git:reset-worktree repository)
  (%check-revision 'git:reset-worktree revision)
  (%with-temporary-index repository #f
    (lambda (options)
      (run repository (list "read-tree" revision) #f options)
      (run repository '("checkout-index" "--all" "--force") #f options)))
  (void))

(define (unmerged? repository)
  (check-repository 'git:unmerged? repository)
  (fx> (bytevector-length (query repository '("ls-files" "--unmerged"))) 0))

;; As Magit's magit-main-branch.
(define (main-branch repository)
  (check-repository 'git:main-branch repository)
  (let ([locals (map branch-name (branches repository "refs/heads"))] [default (config repository "init.defaultBranch")])
    (find (lambda (name) (member name locals))
          (append (if default (list default) '()) '("main" "master" "trunk" "development")))))

(define-record-type (%worktree %make-worktree worktree?)
  (sealed #t)
  (fields path commit branch bare? detached? locked prunable))

(define (worktree-path w) ((%checked 'git:worktree-path worktree? "not a worktree" %worktree-path) w))

(define (worktree-commit w) ((%checked 'git:worktree-commit worktree? "not a worktree" %worktree-commit) w))

(define (worktree-branch w) ((%checked 'git:worktree-branch worktree? "not a worktree" %worktree-branch) w))

(define (worktree-bare? w) ((%checked 'git:worktree-bare? worktree? "not a worktree" %worktree-bare?) w))

(define (worktree-detached? w) ((%checked 'git:worktree-detached? worktree? "not a worktree" %worktree-detached?) w))

(define (worktree-locked w) ((%checked 'git:worktree-locked worktree? "not a worktree" %worktree-locked) w))

(define (worktree-prunable w) ((%checked 'git:worktree-prunable worktree? "not a worktree" %worktree-prunable) w))

(define (%attribute attributes name)
  (exists (lambda (a)
            (cond
              [(string=? a name) #t]
              [(starts-with? a (string-append name " ")) (substring a (fx+ (string-length name) 1) (string-length a))]
              [else #f]))
          attributes))

(define (%folder-config folder arguments)
  (let-values ([(status out err) (call-git folder (cons "config" arguments) #f)])
    (and (eqv? status 0) (let ([ls (lines out)]) (and (pair? ls) (car ls))))))

;; As Magit's magit-list-worktrees: git names the git folder of a worktree
;; whose git folder is kept apart, so a path is its worktree's root when
;; it has one; a bare entry whose core.worktree names a folder is that
;; folder's worktree.
(define (%worktree-of attributes)
  (let* ([path (%attribute attributes "worktree")]
         [found (find-repository path)]
         [bare? (eq? (%attribute attributes "bare") #t)]
         [branch (let ([b (%attribute attributes "branch")]) (and (string? b) (%without-prefix b "refs/heads/")))]
         [locked (%attribute attributes "locked")] [prunable (%attribute attributes "prunable")]
         [linked (and bare? (file-directory? path) (not (equal? (%folder-config path '("--type=bool" "core.bare")) "true"))
                      (let ([w (%folder-config path '("core.worktree"))])
                        (and w (find-repository (if (char=? (string-ref w 0) #\/) w (string-append (with-slash path) w))))))])
    (if linked
        (%make-worktree (repository-root linked) (resolve-commit linked "HEAD") (head-branch linked) #f #f locked prunable)
        (%make-worktree (if found (repository-root found) (with-slash path)) (let ([h (%attribute attributes "HEAD")]) (and (string? h) h))
                        branch bare? (eq? (%attribute attributes "detached") #t) locked prunable))))

(define (worktrees repository)
  (check-repository 'git:worktrees repository)
  (let loop ([items (map text (split-bytes (query repository '("worktree" "list" "--porcelain" "-z")) 0))] [record '()] [acc '()])
    (let ([finished (lambda () (if (null? record) acc (cons (%worktree-of (reverse record)) acc)))])
      (cond
        [(null? items) (reverse (finished))]
        [(string=? (car items) "") (loop (cdr items) '() (finished))]
        [else (loop (cdr items) (cons (car items) record) acc)]))))

;; As Magit's magit-list-module-paths.
(define (modules repository)
  (check-repository 'git:modules repository)
  (fold-right
    (lambda (entry acc)
      (let* ([s (text entry)]
             [tab (let find ([i 0]) (cond [(fx= i (string-length s)) #f] [(char=? (string-ref s i) #\tab) i] [else (find (fx+ i 1))]))]
             [fields (if tab (words (substring s 0 tab)) '())])
        (if (and tab (fx= (length fields) 3) (string=? (car fields) "160000") (string=? (caddr fields) "0"))
            (cons (substring s (fx+ tab 1) (string-length s)) acc)
            acc)))
    '()
    (split-bytes (query repository '("ls-files" "-z" "--stage")) 0)))

(define-record-type (%bisect-log %make-bisect-log bisect-log?)
  (sealed #t)
  (fields steps first-bad))

(define-record-type (%bisect-step %make-bisect-step bisect-step?)
  (sealed #t)
  (fields line commits))

(define-record-type (%bisect-commit %make-bisect-commit bisect-commit?)
  (sealed #t)
  (fields term name subject))

(define (bisect-log-steps l) ((%checked 'git:bisect-log-steps bisect-log? "not a bisect log" %bisect-log-steps) l))

(define (bisect-log-first-bad l) ((%checked 'git:bisect-log-first-bad bisect-log? "not a bisect log" %bisect-log-first-bad) l))

(define (bisect-step-line s) ((%checked 'git:bisect-step-line bisect-step? "not a bisect step" %bisect-step-line) s))

(define (bisect-step-commits s) ((%checked 'git:bisect-step-commits bisect-step? "not a bisect step" %bisect-step-commits) s))

(define (bisect-commit-term c) ((%checked 'git:bisect-commit-term bisect-commit? "not a bisect commit" %bisect-commit-term) c))

(define (bisect-commit-name c) ((%checked 'git:bisect-commit-name bisect-commit? "not a bisect commit" %bisect-commit-name) c))

(define (bisect-commit-subject c) ((%checked 'git:bisect-commit-subject bisect-commit? "not a bisect commit" %bisect-commit-subject) c))

(define (%bracketed-end s from)
  (and (fx< from (string-length s)) (char=? (string-ref s from) #\[)
       (let find ([i (fx+ from 1)])
         (cond
           [(fx= i (string-length s)) #f]
           [(char=? (string-ref s i) #\]) i]
           [else (find (fx+ i 1))]))))

;; A line "# TERM: [HASH] SUBJECT" names a commit the next step marked.
(define (%bisect-commit-of line)
  (and (starts-with? line "# ")
       (let ([colon (let find ([i 2]) (cond [(fx= i (string-length line)) #f]
                                            [(char=? (string-ref line i) #\:) i]
                                            [(char=? (string-ref line i) #\space) #f]
                                            [else (find (fx+ i 1))]))])
         (and colon (fx> colon 2) (fx< (fx+ colon 2) (string-length line)) (char=? (string-ref line (fx+ colon 1)) #\space)
              (let ([end (%bracketed-end line (fx+ colon 2))])
                (and end (fx< (fx+ end 1) (string-length line)) (char=? (string-ref line (fx+ end 1)) #\space)
                     (%make-bisect-commit (substring line 2 colon) (substring line (fx+ colon 3) end)
                                          (substring line (fx+ end 2) (string-length line)))))))))

;; git quotes the term from 2.55 on.
(define %first-bad-prefixes '("# first bad commit: " "# first 'bad' commit: "))

;; As Magit's magit-wash-bisect-log: each step holds the commits named
;; since the step or status line before it.
(define (bisect-log repository)
  (check-repository 'git:bisect-log repository)
  (let loop ([ls (lines (query repository '("bisect" "log")))] [pending '()] [steps '()] [first-bad #f])
    (if (null? ls)
        (%make-bisect-log (reverse steps) first-bad)
        (let ([l (car ls)])
          (cond
            [(starts-with? l "git bisect ") (loop (cdr ls) '() (cons (%make-bisect-step l (reverse pending)) steps) first-bad)]
            [(starts-with? l "# status: ") (loop (cdr ls) '() steps first-bad)]
            [(find (lambda (prefix) (starts-with? l prefix)) %first-bad-prefixes)
             => (lambda (prefix)
                  (let* ([from (string-length prefix)] [end (%bracketed-end l from)])
                    (loop (cdr ls) pending steps (if end (substring l (fx+ from 1) end) first-bad))))]
            [(%bisect-commit-of l) => (lambda (c) (loop (cdr ls) (cons c pending) steps first-bad))]
            [else (loop (cdr ls) pending steps first-bad)])))))

;; A clone has no repository until it ends, so it runs in no queue and
;; joins its repository's log once that repository exists, as git:init's
;; command does.
(define clone
  (case-lambda
    [(url folder arguments on-end) (clone url folder arguments on-end #f #f)]
    [(url folder arguments on-end options) (clone url folder arguments on-end options #f)]
    [(url folder arguments on-end options wrapper)
     (%check-string 'git:clone url)
     (unless (and (string? folder) (fx> (string-length folder) 0) (char=? (string-ref folder 0) #\/))
       (assertion-violation 'git:clone "not an absolute path" folder))
     (check-arguments 'git:clone arguments)
     (unless (procedure? on-end)
       (assertion-violation 'git:clone "not a procedure" on-end))
     (unless (or (not wrapper) (procedure? wrapper))
       (assertion-violation 'git:clone "not a procedure or #f" wrapper))
     (when options
       (unless (processes:options? options)
         (assertion-violation 'git:clone "not processes:options" options))
       (when (or (processes:options-terminal options) (processes:options-separate-stderr options))
         (assertion-violation 'git:clone "git:clone takes a directory, an environment and query-on-exit only" options)))
     (let* ([arguments (append '("clone") arguments (list "--" url folder))]
            [command (%make-command (repository-vector (with-slash folder) "") arguments #f '() '() #f #f #f #f "")]
            [note (lambda (stdout?)
                    (lambda (bytes end)
                      (unless (eof-object? bytes)
                        (%command-parts-set! command (cons bytes (%command-parts command)))
                        (when stdout? (%command-out-parts-set! command (cons bytes (%command-out-parts command)))))))]
            [ended (lambda (status)
                     (when (condition? status)
                       (%command-parts-set! command
                         (cons (string->utf8 (string-append (if (message-condition? status) (condition-message status) "git did not start") "\n"))
                               (%command-parts command))))
                     (let* ([exit (if (fixnum? status) status 127)]
                            [repository (and (eqv? exit 0) (find-repository folder))]
                            [logged (if repository
                                        (%make-command repository arguments exit (%command-parts command) (%command-out-parts command)
                                                       (%command-canceled? command) #f #f #f "")
                                        command)])
                       (%command-exit-set! command exit)
                       (when repository
                         (log! (state-of repository) logged)
                         (command-updated repository logged))
                       (on-end logged)
                       (when repository
                         (command-ended repository logged))))])
       (guard (c [(not (cancelled? c)) (ended c)])
         (let ([process (processes:start (program) (append (global-arguments) arguments)
                          (if wrapper (wrapper (note #t)) (note #t))
                          ended
                          (processes:options [directory (or (and options (processes:options-directory options)) "/")]
                                             [environment (environment-with (or (and options (processes:options-environment options)) '()))]
                                             [query-on-exit (or (not options) (processes:options-query-on-exit options))])
                          (if wrapper (wrapper (note #f)) (note #f)))])
           (processes:close-input! process)))
       command)]))

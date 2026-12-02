#!tuna
(import (git-mode) (git) (git-diff) (commit-graph) (diff-sections) (transient) (ask) (ui) (buffers) (document) (views)
        (layout) (keys) (commands) (modes) (status-line) (timers) (web) (haml) (hooks) (options) (tables))

(define %self (current-owner))

(define (%strings? v) (and (list? v) (for-all string? v)))

(options:define-option arguments '("--graph" "-n256" "--decorate" "--color") %strings?
  "A log buffer's arguments, set locally in each; the session's value is what the log menu starts with elsewhere.")

(options:define-option section-arguments '("-n256" "--decorate") %strings?
  "The log arguments of a buffer's commit lists, such as the status buffer's, set locally.")

(options:define-option show-uncommitted? #t boolean?
  "Whether a log of HEAD starts with an Uncommitted changes row while files are changed.")

(options:define-option refs-after-summary? #f boolean? "Whether a row's ref labels follow its summary.")

(options:define-option header-format "%+b%+N\nAuthor:    %aN <%aE>\nCommitter: %cN <%cE>" string?
  "The format of the headers -h shows under each commit, as git log's --format.")

(options:define-option signatures-limit 256 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "The largest -n with which signatures are read; above it, or with no -n, =S is dropped.")

(options:define-option reflog-limit 256 (lambda (v) (and (fixnum? v) (fx> v 0))) "How many entries a reflog buffer loads at first.")

(options:define-option preview-delay 0.2 (lambda (v) (and (real? v) (>= v 0)))
  "Seconds of no motion after which the commit buffer shows the commit at point.")

(options:define-option auto-more? #f boolean?
  "Whether moving onto Type + to show more history by a section motion or a click doubles the limit.")

(hooks:define-hook summary-highlighters
  "Procedures of a commit's summary, each returning a list of spans, each a list of start, end and face name, that the row draws.")

(hooks:define-hook cherry-sections
  "Procedures of the repository, the head and the upstream of a cherry buffer, each returning section datums drawn after the built-in ones.")

(tables:define-table reflog-faces "Reflog commands, as strings, to the face their name is drawn in.")

(tables:define-table keymap "Keys in log buffers.")

(tables:define-table reflog-keymap "Keys in reflog buffers.")

(tables:define-table cherry-keymap "Keys in cherry buffers.")

(tables:define-table select-keymap "Keys in a log to pick a commit from, git-log:select's.")

(hooks:define-hook mode-hook "Called in each log buffer as its mode is set.")

(hooks:define-hook reflog-mode-hook "Called in each reflog buffer as its mode is set.")

(hooks:define-hook cherry-mode-hook "Called in each cherry buffer as its mode is set.")

(modes:define-major-mode mode
  (parent git-mode:mode)
  (lighter "Git Log")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(modes:define-major-mode reflog-mode
  (parent mode)
  (lighter "Git Reflog")
  (keymap reflog-keymap)
  (hook reflog-mode-hook)
  (plugin-only #t))

(hooks:define-hook select-mode-hook "Called in each log to pick a commit from as its mode is set.")

(modes:define-major-mode select-mode
  (parent mode)
  (lighter "Git Select")
  (keymap select-keymap)
  (hook select-mode-hook)
  (plugin-only #t))

(modes:define-major-mode cherry-mode
  (parent git-mode:mode)
  (lighter "Git Cherry")
  (keymap cherry-keymap)
  (hook cherry-mode-hook)
  (plugin-only #t))

(buffers:define-kind %line)

(define (%draw-styled node view)
  (haml (:span ([data-face (document:node-attribute node 'face)]) (views:draw-children view node))))

(buffers:define-kind %styled (inline) (draw %draw-styled))

(define (%face face . content) (apply %styled `((face . ,face)) content))

;; A buffer's own values belong to this plugin whoever asks for the log,
;; so the user's own local values still beat them.
(define (%set-local! b . settings)
  (buffers:with-buffer b (call-as-owner %self (lambda () (apply options:set-local! settings)))))

;;; Arguments

(define (%starts? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))

(define (%limit-of arguments)
  (let ([a (find (lambda (a) (and (%starts? a "-n") (string->number (substring a 2 (string-length a))))) arguments)])
    (and a (string->number (substring a 2 (string-length a))))))

(define %filters '("--grep=" "--author=" "-G" "-S" "--since=" "--until=" "--no-merges"))

(define (%filtered? arguments) (exists (lambda (a) (exists (lambda (f) (%starts? a f)) %filters)) arguments))

(define %orders '("--topo-order" "--author-date-order" "--date-order"))

(define (%git-arguments arguments files)
  (let* ([arguments (if (fx= (length files) 1) arguments (remove "--follow" arguments))]
         [graph? (and (member "--graph" arguments)
                      (not (member "--reverse" arguments))
                      (not (exists (lambda (a) (exists (lambda (p) (%starts? a p)) '("--follow" "-G" "-S" "-L"))) arguments))
                      #t)]
         [color? (and (member "--color" arguments) #t)]
         [decorate? (and (member "--decorate" arguments) #t)]
         [signature (and (member "--show-signature" arguments)
                         (let ([limit (%limit-of arguments)])
                           (cond
                             [(not limit) (ask:message "Dropping --show-signature because -n isn't set (see git-log:signatures-limit)") #f]
                             [(> limit (signatures-limit))
                              (ask:message "Dropping --show-signature because -n is larger than git-log:signatures-limit")
                              #f]
                             [else "++signature"])))]
         [own (fold-right
                (lambda (a acc)
                  (cond
                    [(member a '("--graph" "--color" "--show-signature")) acc]
                    [(string=? a "--decorate") (cons "--decorate=full" acc)]
                    [(string=? a "++header") (cons (string-append "++header=" (header-format)) acc)]
                    [else (cons a acc)]))
                '() arguments)])
    (values (append (list "--use-mailmap")
                    (if (and graph? (not (exists (lambda (o) (member o arguments)) %orders))) '("--topo-order") '())
                    (if signature (list signature) '())
                    own)
            graph? color? decorate?)))

;;; Rows

(define (%char-index s c from)
  (let scan ([i from])
    (cond
      [(fx= i (string-length s)) #f]
      [(char=? (string-ref s i) c) i]
      [else (scan (fx+ i 1))])))

(define (%highlight-squash summary)
  (let ([marker (find (lambda (m) (%starts? summary m)) '("squash! " "fixup! " "amend! "))])
    (if marker (list (list 0 (fx- (string-length marker) 1) "git-log.keyword-squash")) '())))

(define (%highlight-brackets summary)
  (let loop ([i 0] [acc '()])
    (let ([open (%char-index summary #\[ i)])
      (if (not open)
          (reverse acc)
          (let* ([close (%char-index summary #\] (fx+ open 1))]
                 [close (and close (not (let ([reopen (%char-index summary #\[ (fx+ open 1))]) (and reopen (fx< reopen close)))) close)])
            (if close
                (loop (fx+ close 1) (cons (list open (fx+ close 1) "git-log.keyword") acc))
                (loop (fx+ open 1) acc)))))))

(define (%summary-content summary)
  (let ([spans (list-sort (lambda (a b) (fx< (car a) (car b)))
                          (apply append (map (lambda (entry) (entry summary)) (hooks:entries summary-highlighters))))])
    (let loop ([at 0] [spans spans] [acc '()])
      (cond
        [(null? spans) (reverse (if (fx< at (string-length summary)) (cons (substring summary at (string-length summary)) acc) acc))]
        [(fx< (caar spans) at) (loop at (cdr spans) acc)]
        [else
         (let ([s (car spans)])
           (loop (cadr s) (cdr spans)
                 (cons (%face (caddr s) (substring summary (car s) (cadr s)))
                       (if (fx< at (car s)) (cons (substring summary at (car s)) acc) acc))))]))))

(define (%hash-face signature)
  (case signature
    [(#\G) "git-log.signature-good"]
    [(#\B) "git-log.signature-bad"]
    [(#\U) "git-log.signature-untrusted"]
    [(#\X) "git-log.signature-expired"]
    [(#\Y) "git-log.signature-expired-key"]
    [(#\R) "git-log.signature-revoked"]
    [(#\E) "git-log.signature-error"]
    [else "git-status.hash"]))

(define (%margin-of commit)
  (git-mode:margin (git:commit-name commit)
                   (if (git-mode:margin-committer-date?) (git:commit-committer-time commit) (git:commit-author-time commit))
                   (git:commit-author commit)))

(define (%body-datums entry revision arguments)
  (let ([header (git:log-entry-header entry)] [files (git:log-entry-files entry)])
    (append
      (if header
          (map (lambda (l) (%line '() l "\n")) (%lines header))
          '())
      (if (and files (pair? files) (member "--stat" arguments))
          (list (diff-sections:diffstat-section files `((revision . ,revision)) git-mode:file-section))
          '())
      (if (and files (or (member "-p" arguments) (member "--patch" arguments)))
          (map (lambda (f) (diff-sections:file-section f `((revision . ,revision) (hidden . #f)) git-mode:file-section)) files)
          '()))))

(define (%lines s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (if (fx< start i) (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%row-datum entry arguments graph-row draw-row draw-through labels)
  (let* ([commit (git:log-entry-commit entry)] [name (git:commit-name commit)] [short (git:commit-short-name commit)]
         [after? (refs-after-summary?)]
         [label-content (apply append (map (lambda (l) (list l " ")) labels))]
         [heading (append (list (%margin-of commit) (%face (%hash-face (git:commit-signature commit)) short) " ")
                          (if graph-row (list (draw-row graph-row)) '())
                          (if after? '() label-content)
                          (%summary-content (git:commit-subject commit))
                          (if (and after? (pair? labels)) (cons " " (reverse (cdr (reverse label-content)))) '()))]
         [body (%body-datums entry name arguments)])
    (apply git-mode:commit-section `((type . commit) (value . ,name)) heading
           (if (and graph-row (pair? body))
               (list (draw-through graph-row body (fx+ 1 (string-length short))))
               body))))

;; A rewritten parent that is no real one stands for the hidden commits
;; between, so it is drawn as an indirect edge.
(define (%range? revisions)
  (exists (lambda (r) (or (string=? r "--not") (%starts? r "^") (%contains? r ".."))) revisions))

(define (%contains? s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (string-length s))
           (or (string=? part (substring s i (fx+ i n))) (loop (fx+ i 1)))))))

;; A parent past the limit keeps its lane, but a range's boundary, which
;; the range leaves out, gets none, as git's graph draws none.
(define (%edges repository revisions entries arguments files shown)
  (let* ([rewritten? (or (and (pair? files) (not (member "--follow" arguments))) (member "--simplify-by-decoration" arguments))]
         [real (and rewritten? (git:real-parents repository (map (lambda (e) (git:commit-name (git:log-entry-commit e))) entries)))]
         [cut? (and (%limit-of arguments) (fx= (length entries) (%limit-of arguments)) (not (%filtered? arguments)))]
         [boundary (and cut? (%range? revisions) (git:boundary repository revisions files))])
    (lambda (commit)
      (let ([parents (git:commit-parents commit)]
            [real-ones (and real (hashtable-ref real (git:commit-name commit) '()))])
        (fold-right
          (lambda (p acc)
            (if (or (hashtable-contains? shown p) (and cut? (not (and boundary (member p boundary)))))
                (cons (commit-graph:edge p (if (and real-ones (not (member p real-ones)))
                                               (commit-graph:edge-kind indirect)
                                               (commit-graph:edge-kind direct)))
                      acc)
                acc))
          '() parents)))))

(define (%uncommitted-node head) (commit-graph:node "uncommitted" (list (commit-graph:edge head (commit-graph:edge-kind direct))) (commit-graph:mark uncommitted)))

(ui:define-section-kind uncommitted-section)

;; The row has no hash, but its graph stands in the column the others'
;; does; a gap that is no text holds the place, so a copied row is its
;; words alone.
(define (%draw-hash-gap node view)
  (haml (:span.git-log-hash-gap ([style (format "--git-log-hash-width:~ach" (document:node-attribute node 'width 0))]))))

(buffers:define-kind %hash-gap (content atom) (draw %draw-hash-gap))

(define (%uncommitted-datum count graph-row draw-row hash-width)
  (uncommitted-section '((type . uncommitted) (value . #f))
    (append (if graph-row
                (list (%hash-gap `((width . ,(fx+ hash-width 1)))) (draw-row graph-row))
                '())
            (list (format "Uncommitted changes (~a)" count)))))

(define (%rows repository revisions arguments files uncommitted head)
  (let-values ([(git-arguments graph? color? decorate?) (%git-arguments arguments files)])
    (let* ([entries (git:log repository revisions git-arguments files)]
           [draw-row (if color? commit-graph:row commit-graph:plain-row)]
           [draw-through (if color? commit-graph:through commit-graph:plain-through)]
           [facts (and decorate? (git-mode:buffer-ref-facts (buffers:current)))]
           [shown (let ([t (make-hashtable string-hash string=?)])
                    (for-each (lambda (e) (hashtable-set! t (git:commit-name (git:log-entry-commit e)) #t)) entries)
                    t)]
           [at-head (or head (and graph? (git:resolve-commit repository "HEAD")))]
           [head (and uncommitted at-head (hashtable-contains? shown at-head) at-head)]
           [graph-rows (and graph?
                            (let ([edges (%edges repository revisions entries git-arguments files shown)])
                              (commit-graph:layout
                                (append (if head (list (%uncommitted-node head)) '())
                                        (map (lambda (e)
                                               (let ([c (git:log-entry-commit e)])
                                                 (commit-graph:node (git:commit-name c) (edges c)
                                                                    (and (equal? (git:commit-name c) at-head) (commit-graph:mark head)))))
                                             entries)))))]
           [rows (let loop ([es entries] [gs (if (and graph-rows head) (cdr graph-rows) graph-rows)] [acc '()])
                   (if (null? es)
                       (reverse acc)
                       (loop (cdr es) (and gs (cdr gs))
                             (cons (%row-datum (car es) arguments (and gs (car gs)) draw-row draw-through
                                               (if facts (git-mode:ref-labels facts (git:commit-refs (git:log-entry-commit (car es)))) '()))
                                   acc))))])
      (values (append (if head
                          (list (%uncommitted-datum uncommitted (and graph-rows (car graph-rows)) draw-row
                                                    (string-length (git:commit-short-name (git:log-entry-commit (car entries))))))
                          '())
                      rows)
              entries))))

(define (commit-rows repository revisions arguments files)
  (unless (git:repository? repository)
    (assertion-violation 'git-log:commit-rows "not a repository" repository))
  (for-each (lambda (v) (unless (%strings? v) (assertion-violation 'git-log:commit-rows "not a list of strings" v)))
            (list revisions arguments files))
  (let-values ([(rows entries) (%rows repository revisions arguments files #f #f)])
    rows))

;;; Log buffers

(define (%value revisions arguments files uncommitted?)
  `((revisions . ,revisions) (arguments . ,arguments) (files . ,files) (uncommitted? . ,uncommitted?)))

(define (%value-ref v key) (cdr (assq key v)))

(define (%joined words separator)
  (fold-left (lambda (acc w) (if (string=? acc "") w (string-append acc separator w))) "" words))

(define (%value-name v)
  (string-append (%joined (%value-ref v 'revisions) " ")
                 (if (null? (%value-ref v 'files)) "" (string-append " -- " (%joined (%value-ref v 'files) " ")))))

(commands:define-command (double-limit)
  "Doubles the number of commits the buffer loads, or loads 256 when it has no limit."
  (%set-limit! (lambda (n) (* n 2))))

(commands:define-command (half-limit)
  "Halves the number of commits the buffer loads, never below one, or loads 256 when it has no limit."
  (%set-limit! (lambda (n) (max 1 (quotient n 2)))))

(commands:define-command (toggle-limit)
  "Removes the buffer's limit on the number of commits it loads, or sets it to 256."
  (%set-limit! (lambda (n) #f)))

(ui:define-link more-link double-limit)

(define (%refresh-log! b) (%refresh-log-under! b '()))

(define (%refresh-log-under! b header)
  (buffers:with-buffer b
    (let* ([repository (git-mode:repository)] [v (git-mode:value)] [arguments (%value-ref v 'arguments)]
           [files (%value-ref v 'files)]
           [status (and (%value-ref v 'uncommitted?) (show-uncommitted?) (git:status repository))]
           [changed (if status (+ (length (git:status-entries status)) (length (git:status-untracked status))) 0)]
           [uncommitted (and (> changed 0) changed)])
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (append
          header
          (guard (c [(git:failed-condition? c)
                     (map (lambda (l) (%line '() l "\n")) (%lines (git:command-output (git:failure-command c))))])
            (let-values ([(rows entries) (%rows repository (%value-ref v 'revisions) arguments files uncommitted (and status (git:status-head status)))])
              (append rows
                      (if (eqv? (length entries) (%limit-of arguments))
                          (list (ui:section '((type . longer) (value . #f)) (list (more-link '() "Type + to show more history"))))
                          '()))))
          (git-mode:history-links b))))
    (diff-sections:refine! b)))

(define (%go-to-commit! view b name)
  (let ([s (find (lambda (s) (and (eq? (ui:section-type s) 'commit) (equal? (ui:section-value s) name))) (ui:top-sections b))])
    (and s (begin (views:set-point! view (ui:section-heading-start s)) #t))))

(define (%side-in-log section view)
  (and (memq (ui:section-type section) '(file hunk)) 'committed))

(define (%log-source b)
  (lambda (container external files)
    (let-values ([(repository arguments) (buffers:with-buffer b (values (git-mode:repository) (git:diff-arguments)))])
      (git:show-with repository (ui:section-value container) arguments external files))))

(define (%log-buffer repository)
  (let ([b (git-mode:buffer repository "git-log" mode %refresh-log!)])
    (%set-local! b git-mode:value-name %value-name git-mode:side %side-in-log diff-sections:source (%log-source b))
    b))

(define (%show-log! repository revisions log-arguments files uncommitted?)
  (let* ([from (git-mode:value-at-point '(commit branch))] [b (%log-buffer repository)]
         [target (and from (git:resolve-commit repository from))])
    (%set-local! b arguments (append log-arguments (git-mode:files-argument files)))
    (git-mode:show-value! b (%value revisions log-arguments files uncommitted?))
    (git-mode:show-buffer! b)
    (let ([v (layout:selected-view)])
      (when (eq? (views:buffer v) b)
        (unless (and target (%go-to-commit! v b target))
          (views:set-point! v (or (views:next-stop v 0) 0)))))
    b))

(define (show repository revisions log-arguments files)
  (unless (git:repository? repository)
    (assertion-violation 'git-log:show "not a repository" repository))
  (for-each (lambda (v) (unless (%strings? v) (assertion-violation 'git-log:show "not a list of strings" v)))
            (list revisions log-arguments files))
  (%show-log! repository revisions log-arguments files #f))

(define (show-locked repository revisions log-arguments files)
  (unless (git:repository? repository)
    (assertion-violation 'git-log:show-locked "not a repository" repository))
  (for-each (lambda (v) (unless (%strings? v) (assertion-violation 'git-log:show-locked "not a list of strings" v)))
            (list revisions log-arguments files))
  (let* ([v (%value revisions log-arguments files #f)]
         [b (git-mode:buffer repository "git-log" mode %refresh-log! v)])
    (%set-local! b git-mode:value-name %value-name git-mode:side %side-in-log diff-sections:source (%log-source b)
                 arguments (append log-arguments (git-mode:files-argument files)))
    (buffers:rename! b (git-mode:buffer-name b (%value-name v)))
    (git-mode:show-value! b v)
    (git-mode:show-buffer! b)
    (let ([view (layout:selected-view)])
      (when (eq? (views:buffer view) b)
        (views:set-point! view (or (views:next-stop view 0) 0))))
    b))

;; As Magit's magit-log-select.
(define %select-arguments '("-n256" "--graph"))

(define-record-type %choice
  (sealed #t)
  (fields usage pick quit))

(define %choices (make-weak-eq-hashtable))

(define (%draw-usage node view)
  (haml (:p.git-log-select-usage (views:draw-children view node))))

(buffers:define-kind %usage (draw %draw-usage))

;; Tuna has no header line, so the usage is the first line of the log.
(define (%refresh-select! b)
  (let ([choice (eq-hashtable-ref %choices b #f)])
    (%refresh-log-under! b (if choice (list (%usage '() (%choice-usage choice) "\n")) '()))))

(define (%squash-subject? s)
  (exists (lambda (p) (%starts? s p)) '("squash!" "fixup!" "amend!")))

(define (select repository usage pick quit)
  (unless (git:repository? repository) (assertion-violation 'git-log:select "not a repository" repository))
  (unless (string? usage) (assertion-violation 'git-log:select "not a string" usage))
  (unless (procedure? pick) (assertion-violation 'git-log:select "not a procedure" pick))
  (unless (or (not quit) (procedure? quit)) (assertion-violation 'git-log:select "not a procedure or #f" quit))
  (let* ([from (git-mode:value-at-point '(commit))] [initial (and from (git:resolve-commit repository from))]
         [b (git-mode:buffer repository "git-log-select" select-mode %refresh-select!)])
    (eq-hashtable-set! %choices b (make-%choice usage pick quit))
    (%set-local! b git-mode:value-name %value-name git-mode:side %side-in-log diff-sections:source (%log-source b)
                 arguments %select-arguments)
    (git-mode:show-value! b (%value (list (or (%current-branch repository) "HEAD")) %select-arguments '() #f))
    (git-mode:show-buffer! b)
    (let ([v (layout:selected-view)])
      (when (eq? (views:buffer v) b)
        (unless (and initial (%go-to-commit! v b initial))
          (let ([rows (filter (lambda (s) (eq? (ui:section-type s) 'commit)) (ui:top-sections b))])
            (let ([first (or (find (lambda (s) (not (%squash-subject? (or (git:summary repository (ui:section-value s)) "")))) rows)
                             (and (pair? rows) (car rows)))])
              (if first
                  (views:set-point! v (ui:section-heading-start first))
                  (views:set-point! v (or (views:next-stop v 0) 0))))))))
    (ask:message usage)
    b))

(define (%chosen who)
  (let* ([b (buffers:current)] [choice (and b (eq-hashtable-ref %choices b #f))])
    (unless choice (error who "Not in a log to pick a commit from"))
    choice))

(commands:define-command (select-pick)
  "Picks the commit at point: kills the log, quitting its view, and calls the procedure that asked for the commit."
  (let* ([choice (%chosen 'git-log:select-pick)] [commit (git-mode:value-at-point '(commit))])
    (unless commit (error 'git-log:select-pick "No commit at point"))
    (commands:run git-mode:quit '(4))
    ((%choice-pick choice) commit)))

(commands:define-command (select-quit)
  "Kills the log to pick a commit from, quitting its view, and calls the asker's quit procedure."
  (let ([choice (%chosen 'git-log:select-quit)])
    (commands:run git-mode:quit '(4))
    (when (%choice-quit choice) ((%choice-quit choice)))))

(define (%from-menu! revisions menu-arguments uncommitted?)
  (let-values ([(files arguments) (git-mode:arguments-files menu-arguments)])
    (%show-log! (git-mode:current-repository) revisions arguments files uncommitted?)))

(define (%set-limit! next) (%set-limit-in! (buffers:current) next))

(define (%set-limit-in! b next)
  (let ([v (and (modes:derived? (modes:major-mode b) mode) (buffers:with-buffer b (git-mode:value)))])
    (unless v
      (error 'git-log:double-limit "Not in a log buffer"))
    (if (eq? (modes:major-mode b) reflog-mode)
        (let* ([limit (cdr (assq 'limit v))] [n (if limit (next limit) 256)])
          (git-mode:set-value! b (cons (cons 'limit n) (remp (lambda (p) (eq? (car p) 'limit)) v))))
        (let* ([old (%value-ref v 'arguments)] [limit (%limit-of old)] [n (if limit (next limit) 256)]
               [rest (remp (lambda (a) (and (%starts? a "-n") (string->number (substring a 2 (string-length a))))) old)]
               [new (if n (cons (string-append "-n" (number->string n)) rest) rest)])
          (git-mode:set-value! b (%value (%value-ref v 'revisions) new (%value-ref v 'files) (%value-ref v 'uncommitted?)))
          (%set-local! b arguments (append new (git-mode:files-argument (%value-ref v 'files))))))
    (git-mode:refresh-buffer b)))

;;; Log commands

(define (%current-branch repository) (git:status-branch (git:status repository)))

(transient:define-menu menu "Showing logs." (title "Log") (arguments arguments))

(commands:define-command (current [menu-arguments (transient:arguments menu)])
  "Shows the log of the current branch, or of HEAD when it is detached."
  (%from-menu! (list (or (%current-branch (git-mode:current-repository)) "HEAD")) menu-arguments #t))

(commands:define-command (head [menu-arguments (transient:arguments menu)])
  "Shows the log of HEAD."
  (%from-menu! '("HEAD") menu-arguments #t))

(define (%split-at s c)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%split-revisions answer)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length answer)) (reverse (if (fx< start i) (cons (substring answer start i) acc) acc))]
      [(memv (string-ref answer i) '(#\, #\space)) (loop (fx+ i 1) (fx+ i 1) (if (fx< start i) (cons (substring answer start i) acc) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%read-revisions prompt)
  (let* ([repository (git-mode:current-repository)]
         [default (or (git-mode:value-at-point '(branch commit)) (git:previous-branch repository))]
         [answer (ask:line-with-candidates (git-mode:question prompt default) (git:refs repository) default)]
         [revisions (%split-revisions answer)])
    (if (and (null? revisions) default) (list default) revisions)))

(commands:define-command (other [revisions (%read-revisions "Log rev,s")] [menu-arguments (transient:arguments menu)])
  "Shows the log of REVISIONS: branches, tags, commits or ranges."
  (unless (and (%strings? revisions) (pair? revisions))
    (assertion-violation 'git-log:other "not a list of revisions" revisions))
  (%from-menu! revisions menu-arguments #f))

(define (%rebased-branch repository)
  (let ([file (string-append (git:repository-git-folder repository) "rebase-merge/head-name")]
        [apply-file (string-append (git:repository-git-folder repository) "rebase-apply/head-name")])
    (let ([found (cond [(file-exists? file) file] [(file-exists? apply-file) apply-file] [else #f])])
      (and found
           (let ([line (call-with-input-file found get-line)])
             (and (string? line) (if (%starts? line "refs/heads/") (substring line 11 (string-length line)) line)))))))

(define (%related-revisions repository)
  (let* ([current (%current-branch repository)]
         [rebase (and (not current) (%rebased-branch repository))]
         [branch (or current rebase (and (not current) (git:previous-branch repository)))]
         [head (and (not current) (or rebase (not branch)) "HEAD")])
    (if branch
        (let* ([push-remote (git:push-remote repository branch)]
               [push (and push-remote
                          (let ([target (string-append push-remote "/" branch)])
                            (and (git:resolve-commit repository (string-append "refs/remotes/" target)) target)))]
               [upstream (git:upstream repository branch)]
               [upup (and upstream (member upstream (map git:branch-name (git:branches repository "refs/heads")))
                          (git:upstream repository upstream))])
          (filter values (list branch head push upstream upup)))
        (list "HEAD"))))

(commands:define-command (related [menu-arguments (transient:arguments menu)])
  "Shows the log of the current branch, its push branch, its upstream and the upstream's own upstream when that is a local branch."
  (%from-menu! (%related-revisions (git-mode:current-repository)) menu-arguments #t))

(define (%with-detached-head repository revisions)
  (if (%current-branch repository) revisions (cons "HEAD" revisions)))

(commands:define-command (local-branches [menu-arguments (transient:arguments menu)])
  "Shows the log of every local branch, and of HEAD when it is detached."
  (%from-menu! (%with-detached-head (git-mode:current-repository) '("--branches")) menu-arguments #t))

(commands:define-command (all-branches [menu-arguments (transient:arguments menu)])
  "Shows the log of every local and remote branch, and of HEAD when it is detached."
  (%from-menu! (%with-detached-head (git-mode:current-repository) '("--branches" "--remotes")) menu-arguments #t))

(commands:define-command (all [menu-arguments (transient:arguments menu)])
  "Shows the log of every ref."
  (%from-menu! '("--all") menu-arguments #t))

(commands:define-command (matching-branches [pattern (ask:line "Type a pattern to pass to --branches: ")] [menu-arguments (transient:arguments menu)])
  "Shows the log of HEAD and of the branches matching PATTERN."
  (%from-menu! (list "HEAD" (string-append "--branches=" pattern)) menu-arguments #f))

(commands:define-command (matching-tags [pattern (ask:line "Type a pattern to pass to --tags: ")] [menu-arguments (transient:arguments menu)])
  "Shows the log of HEAD and of the tags matching PATTERN."
  (%from-menu! (list "HEAD" (string-append "--tags=" pattern)) menu-arguments #f))

(commands:define-command (show-menu)
  "Shows the log menu, for the current branch."
  (transient:show! menu (git:head-branch (git-mode:current-repository))))

;;; Moving in a log

(define (%short repository name) (git:commit-short-name (car (git:commits repository name 1))))

(commands:define-command (move-to-parent [n (commands:prefix-number)])
  "Moves to the row of the commit's Nth parent among the rows after it."
  (let* ([v (views:current)] [b (and v (views:buffer v))] [s (and b (ui:section-at v))])
    (when (and s (modes:derived? (modes:major-mode b) mode) (eq? (ui:section-type s) 'commit))
      (let* ([repository (git-mode:current-repository)]
             [parent-rev (format "~a^~a" (%short repository (ui:section-value s)) n)]
             [parent (git:resolve-commit repository parent-rev)])
        (unless parent
          (error 'git-log:move-to-parent (format "Parent ~a does not exist" parent-rev)))
        (let ([found (find (lambda (t) (and (> (document:node-start t) (document:node-start s)) (eq? (ui:section-type t) 'commit)
                                            (equal? (ui:section-value t) parent)))
                           (ui:top-sections b))])
          (if found
              (views:set-point! v (ui:section-heading-start found))
              (error 'git-log:move-to-parent (format "Parent ~a not found.  Try typing + first" (%short repository parent)))))))))

(define (%fixup-target repository name)
  (let* ([subject (or (git:summary repository name) "")]
         [marker (find (lambda (m) (%starts? subject m)) '("fixup! " "squash! " "amend! "))]
         [target (and marker
                      (git:resolve-commit repository
                        (format "~a^{/^~a}" name (git:quote-pattern (substring subject (string-length marker) (string-length subject))))))])
    (and target (%short repository target))))

(define (%read-jump)
  (let* ([repository (git-mode:current-repository)]
         [at (git-mode:value-at-point '(commit))]
         [default (or (and at (%fixup-target repository at)) (%current-branch repository))])
    (let ([answer (ask:line-with-candidates (git-mode:question "In log, jump to" default) (git:refs repository) default)])
      (if (and (string=? answer "") default) default answer))))

(commands:define-command (move-to-revision [revision (%read-jump)])
  "Moves to the row of REVISION in the log buffer; outside one, shows the repository's log buffer first, or the log of every branch."
  (unless (string? revision)
    (assertion-violation 'git-log:move-to-revision "not a string" revision))
  (let* ([repository (git-mode:current-repository)] [b (buffers:current)])
    (unless (modes:derived? (modes:major-mode b) mode)
      (let ([existing (git-mode:unlocked-buffer repository mode)])
        (if existing
            (layout:switch-to-buffer existing)
            (%show-log! repository (%with-detached-head repository '("--branches" "--remotes")) (arguments) '() #t))))
    (let ([v (layout:selected-view)] [name (git:resolve-commit repository revision)])
      (unless (and name (%go-to-commit! v (views:buffer v) name))
        (error 'git-log:move-to-revision (string-append revision " isn't visible in the current log buffer"))))))

(define (%revision-view repository)
  (let ([commit-buffer (git-mode:unlocked-buffer repository git-diff:revision-mode)])
    (and commit-buffer (find (lambda (v) (eq? (views:buffer v) commit-buffer)) (layout:views)))))

(commands:define-command (quit [kill (commands:prefix-argument)])
  "Quits as git-mode:quit; with a negative argument, quits the view of the commit buffer instead."
  (if (and kill (< (commands:prefix-number) 0))
      (let ([v (%revision-view (git-mode:current-repository))])
        (unless v
          (error 'git-log:quit "No revision buffer in this frame"))
        (layout:select! v)
        (commands:run git-mode:quit (and (< (commands:prefix-number) -1) (list (- (commands:prefix-number))))))
      (commands:run git-mode:quit kill)))

;;; The preview of the commit at point, and more history on motion

(define %preview #f)

(define %section-motions
  (list ui:section-forward ui:section-backward ui:section-forward-sibling ui:section-backward-sibling ui:section-up))

(define (%motion-or-click?)
  (or (memq (commands:this-command) %section-motions)
      (let ([keys (keys:command-keys)]) (and keys (or (%starts? keys "<mouse") (%starts? keys "<down-mouse"))))))

(define (%previewing-mode? b)
  (or (modes:derived? (modes:major-mode b) mode) (modes:derived? (modes:major-mode b) cherry-mode)))

(define (%section-moved view section)
  (let ([b (views:buffer view)])
    (when (and b section (%previewing-mode? b))
      (cond
        [(eq? (ui:section-type section) 'commit)
         (let ([repository (buffers:with-buffer b (git-mode:repository))] [name (ui:section-value section)])
           (when (%revision-view repository)
             (when %preview (timers:cancel! %preview))
             (set! %preview
               (call-as-owner %self
                 (lambda ()
                   (timers:run-after (preview-delay)
                     (lambda ()
                       (set! %preview #f)
                       (when (%revision-view repository)
                         (git-diff:show-revision repository name (git:diff-arguments))))))))))]
        [(and (eq? (ui:section-type section) 'longer) (auto-more?) (%motion-or-click?))
         (let ([at (document:node-start section)])
           (call-as-owner %self
             (lambda ()
               (spawn-task
                 (lambda (restore)
                   (%set-limit-in! b (lambda (n) (* n 2)))
                   (let ([row (find (lambda (s) (= (document:node-start s) at)) (ui:top-sections b))])
                     (when row (views:set-point! view (ui:section-heading-start row)))))))))]))))

;;; Changing a buffer's arguments

(transient:define-menu arguments-menu "Changing a log buffer's arguments." (title "Log arguments") (arguments arguments))

(transient:define-menu section-arguments-menu "Changing the log arguments of a buffer's commit lists."
  (title "Log arguments")
  (arguments section-arguments))

(commands:define-command (show-arguments-menu)
  "Shows the menu of the log buffer's arguments."
  (let ([b (buffers:current)])
    (cond
      [(and b (eq? (modes:major-mode b) reflog-mode)) (error 'git-log:show-arguments-menu "Cannot change log arguments in reflog buffers")]
      [(and b (eq? (modes:major-mode b) cherry-mode)) (error 'git-log:show-arguments-menu "Cannot change log arguments in cherry buffers")]
      [else (git-mode:current-repository) (transient:show! arguments-menu)])))

(commands:define-command (show-section-arguments-menu)
  "Shows the menu of the log arguments of the buffer's commit lists."
  (git-mode:current-repository)
  (transient:show! section-arguments-menu))

(define (%refresh-arguments! menu-arguments set-session?)
  (let ([b (buffers:current)])
    (let-values ([(files rest) (git-mode:arguments-files menu-arguments)])
      (if (modes:derived? (modes:major-mode b) mode)
          (let ([v (buffers:with-buffer b (git-mode:value))])
            (%set-local! b arguments menu-arguments)
            (git-mode:set-value! b (%value (%value-ref v 'revisions) rest files (%value-ref v 'uncommitted?)))
            (when set-session? (call-as-owner %self (lambda () (options:set! arguments menu-arguments)))))
          (begin
            (%set-local! b section-arguments rest)
            (when set-session? (call-as-owner %self (lambda () (options:set! section-arguments rest))))))
      (git-mode:refresh-buffer b))))

(commands:define-command (refresh [menu-arguments (transient:arguments arguments-menu)])
  "Sets the buffer's log arguments to the menu's and refreshes it."
  (%refresh-arguments! menu-arguments #f))

(commands:define-command (set-and-refresh [menu-arguments (transient:arguments arguments-menu)])
  "As git-log:refresh, and sets the arguments for the session."
  (%refresh-arguments! menu-arguments #t))

(commands:define-command (refresh-sections [menu-arguments (transient:arguments section-arguments-menu)])
  "Sets the log arguments of the buffer's commit lists to the menu's and refreshes it."
  (%refresh-arguments! menu-arguments #f))

(commands:define-command (set-and-refresh-sections [menu-arguments (transient:arguments section-arguments-menu)])
  "As git-log:refresh-sections, and sets the arguments for the session."
  (%refresh-arguments! menu-arguments #t))

;;; The reflog

(define (%reflog-subject subject)
  (let* ([colon (%char-index subject #\: 0)]
         [plain (find (lambda (w) (%starts? subject w)) '("merge " "autosave " "restart " "rewritten "))])
    (cond
      [plain (values (substring plain 0 (fx- (string-length plain) 1)) (substring subject (string-length plain) (string-length subject)))]
      [(and colon (fx< (fx+ colon 1) (string-length subject)) (char=? (string-ref subject (fx+ colon 1)) #\space))
       (values (substring subject 0 colon) (substring subject (fx+ colon 2) (string-length subject)))]
      [else (values #f subject)])))

(define (%reflog-label refsub)
  (let* ([words (remove "" (%split-at refsub #\space))]
         [command (car words)]
         [options (filter (lambda (w) (%starts? w "-")) (cdr words))]
         [type (let ([t (find (lambda (w) (%starts? w "(")) (cdr words))])
                 (and t (substring t 1 (fx- (string-length t) (if (char=? (string-ref t (fx- (string-length t) 1)) #\)) 1 0)))))]
         [label (if (string=? command "commit") (or type command) command)]
         [text (if (string=? command "commit") label (%joined (append (list command) options (if type (list type) '())) " "))])
    (values text (tables:ref reflog-faces label "git-log.reflog-other"))))

(define (%pad s width) (string-append s (make-string (fxmax 0 (fx- width (string-length s))) #\space)))

(define (%reflog-row entry)
  (let-values ([(refsub message) (%reflog-subject (git:reflog-entry-subject entry))])
    (git-mode:commit-section `((type . commit) (value . ,(git:reflog-entry-name entry)))
      (append
        (list (git-mode:margin (git:reflog-entry-name entry) (git:reflog-entry-time entry) (git:reflog-entry-author entry))
              (%face "git-status.hash" (git:reflog-entry-name entry)) " " (%pad (number->string (git:reflog-entry-index entry)) 2) " ")
        (if refsub
            (let-values ([(text face) (%reflog-label refsub)]) (list (%face face text) (%pad "" (fx- 17 (string-length text)))))
            '())
        (list message)))))

(define (%refresh-reflog! b)
  (buffers:with-buffer b
    (let* ([repository (git-mode:repository)] [v (git-mode:value)] [limit (cdr (assq 'limit v))]
           [entries (git:reflog repository (cdr (assq 'ref v)) (or limit 1000000))])
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (append (map %reflog-row entries)
                (if (eqv? (length entries) limit)
                    (list (ui:section '((type . longer) (value . #f)) (list (more-link '() "Type + to show more history"))))
                    '())
                (git-mode:history-links b))))))

(define (%show-reflog! ref)
  (let* ([repository (git-mode:current-repository)] [b (git-mode:buffer repository "git-reflog" reflog-mode %refresh-reflog!)])
    (%set-local! b git-mode:value-name (lambda (v) (cdr (assq 'ref v))))
    (git-mode:show-value! b `((ref . ,ref) (limit . ,(reflog-limit))))
    (git-mode:show-buffer! b)
    (let ([v (layout:selected-view)]) (when (eq? (views:buffer v) b) (views:set-point! v (or (views:next-stop v 0) 0))))
    b))

(commands:define-command (reflog-current)
  "Shows the reflog of the current branch, or of HEAD when it is detached."
  (%show-reflog! (or (%current-branch (git-mode:current-repository)) "HEAD")))

(define (%read-reflog-ref)
  (let* ([repository (git-mode:current-repository)]
         [default (or (git-mode:value-at-point '(branch)) (%current-branch repository))]
         [answer (ask:line-with-candidates (git-mode:question "Show reflog for" default)
                                           (git:output-lines (git:query repository '("for-each-ref" "--format=%(refname:short)" "refs/heads" "refs/stash")))
                                           default)])
    (if (and (string=? answer "") default) default answer)))

(commands:define-command (reflog-other [ref (%read-reflog-ref)])
  "Shows the reflog of REF."
  (%show-reflog! ref))

(commands:define-command (reflog-head)
  "Shows the reflog of HEAD."
  (%show-reflog! "HEAD"))

;;; Cherries

(define (%cherry-row cherry)
  (git-mode:commit-section `((type . commit) (value . ,(git:cherry-name cherry)))
    (list (git-mode:margin (git:cherry-name cherry) (git:cherry-time cherry) (git:cherry-author cherry))
          (%face (if (git:cherry-equivalent? cherry) "git-log.cherry-equivalent" "git-log.cherry-unmatched")
                 (if (git:cherry-equivalent? cherry) "-" "+"))
          " " (%face "git-status.hash" (git:cherry-name cherry)) " " (git:cherry-subject cherry))))

(define (%branch-label b ref)
  (let ([labels (git-mode:ref-labels (git-mode:buffer-ref-facts b) (list ref))]) (if (pair? labels) (car labels) ref)))

(define (%full-ref repository name)
  (cond
    [(member name (map git:branch-name (git:branches repository "refs/heads"))) (string-append "refs/heads/" name)]
    [else (string-append "refs/remotes/" name)]))

(define (%refresh-cherry! b)
  (buffers:with-buffer b
    (let* ([repository (git-mode:repository)] [v (git-mode:value)] [head (cdr (assq 'head v))] [upstream (cdr (assq 'upstream v))]
           [cherries (git:cherries repository upstream head)])
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (append
          (list (%line '() "Head:     " (%branch-label b (%full-ref repository head)) " " (or (git:summary repository head) "") "\n")
                (%line '() "Upstream: " (%branch-label b (%full-ref repository upstream)) " " (or (git:summary repository upstream) "") "\n")
                (%line '() "\n"))
          (if (null? cherries)
              '()
              (list (apply ui:section '((type . cherries) (value . #f)) (format "Cherry commits (~a)" (length cherries))
                           (map %cherry-row cherries))))
          (apply append (map (lambda (entry) (entry repository head upstream)) (hooks:entries cherry-sections)))
          (git-mode:history-links b))))))

(define (%read-cherry-head)
  (let* ([repository (git-mode:current-repository)] [default (%current-branch repository)]
         [names (map git:branch-name (git:branches repository "refs/heads"))])
    (let ([answer (ask:line-with-candidates (git-mode:question "Cherry head" default) names default)])
      (if (and (string=? answer "") default) default answer))))

(define (%read-cherry-upstream head)
  (let* ([repository (git-mode:current-repository)] [default (git:upstream repository head)]
         [names (remove head (append (map git:branch-name (git:branches repository "refs/heads")) (git:remote-branches repository)))])
    (let ([answer (ask:line-with-candidates (git-mode:question "Cherry upstream" default) names default)])
      (if (and (string=? answer "") default) default answer))))

(define (%read-cherry)
  (let ([head (%read-cherry-head)])
    (values head (%read-cherry-upstream head))))

(commands:define-command (cherry [(head upstream) (%read-cherry)])
  "Shows the commits of HEAD that UPSTREAM lacks, each + or, when an equivalent change is in UPSTREAM, -."
  (unless (and (string? head) (string? upstream))
    (assertion-violation 'git-log:cherry "not a string" head upstream))
  (let* ([repository (git-mode:current-repository)] [b (git-mode:buffer repository "git-cherry" cherry-mode %refresh-cherry!)])
    (%set-local! b git-mode:value-name (lambda (v) (string-append (cdr (assq 'upstream v)) ".." (cdr (assq 'head v)))))
    (git-mode:show-value! b `((head . ,head) (upstream . ,upstream)))
    (git-mode:show-buffer! b)
    b))

;;; Shortlog

(options:define-option %shortlog-arguments '("--numbered" "--summary") %strings? "The shortlog menu's arguments.")

(transient:define-menu shortlog-menu "Summarising history by author." (title "Shortlog") (arguments %shortlog-arguments))

(define (%refresh-shortlog! b)
  (buffers:with-buffer b
    (let ([v (git-mode:value)])
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (map (lambda (l) (%line '() l "\n")) (%lines (git:shortlog (git-mode:repository) (cdr v) (car v))))))))

(define (%show-shortlog! revision menu-arguments)
  (let* ([repository (git-mode:current-repository)] [b (git-mode:buffer repository "git-shortlog" git-mode:mode %refresh-shortlog!)])
    (git-mode:show-value! b (cons revision menu-arguments))
    (layout:select! (layout:display-buffer b layout:display-in-other-view))))

(define (%current-tag repository)
  (let ([tags (git:output-lines (git:query repository '("tag" "--points-at" "HEAD")))]) (and (pair? tags) (car tags))))

(define (%read-since)
  (let* ([repository (git-mode:current-repository)] [default (%current-tag repository)]
         [answer (ask:line-with-candidates (git-mode:question "Shortlog since" default) (git:refs repository) default)])
    (if (and (string=? answer "") default) default answer)))

(commands:define-command (shortlog-since [revision (%read-since)] [menu-arguments (transient:arguments shortlog-menu)])
  "Shows a summary by author of the commits since REVISION."
  (%show-shortlog! (string-append revision "..") menu-arguments))

(commands:define-command (shortlog-range [range (ask:line-with-candidates "Shortlog for revision or range: " (git:refs (git-mode:current-repository)))]
                                         [menu-arguments (transient:arguments shortlog-menu)])
  "Shows a summary by author of the commits of RANGE."
  (%show-shortlog! range menu-arguments))

(commands:define-command (show-shortlog-menu)
  "Shows the shortlog menu."
  (git-mode:current-repository)
  (transient:show! shortlog-menu))

;;; Uncommitted changes

(define (%worktree-spec) (git-diff:range-spec "HEAD"))

(commands:define-command (show-uncommitted)
  "Shows the diff of HEAD against the working tree."
  (let ([b (git-diff:show (git-mode:current-repository) (%worktree-spec) (git:diff-arguments))])
    (layout:select! (layout:display-buffer b))))

(define (%uncommitted-diff section view) (commands:run show-uncommitted) #t)

;;; The status line

(define (description b)
  (unless (buffers:buffer? b)
    (assertion-violation 'git-log:description "not a buffer" b))
  (let ([v (buffers:with-buffer b (git-mode:value))])
    (cond
      [(eq? (modes:major-mode b) reflog-mode) (string-append "Reflog for " (cdr (assq 'ref v)))]
      [(and v (modes:derived? (modes:major-mode b) mode))
       (let ([arguments (%value-ref v 'arguments)] [files (%value-ref v 'files)])
         (string-append "Commits in " (%joined (%value-ref v 'revisions) " ")
                        (if (member "--reverse" arguments) " in reverse" "")
                        (if (pair? files) (string-append " touching " (%joined files " ")) "")
                        (let ([l (find (lambda (a) (%starts? a "-L")) arguments)]) (if l (string-append " " l) ""))))]
      [else #f])))

(define (%show-heading view)
  (let ([b (views:buffer view)])
    (and b (buffers:live? b) (modes:derived? (modes:major-mode b) mode) (description b))))

(status-line:define-segment heading (show %show-heading))

;;; Menus' entries

;; As Magit's magit-read-file-trace: the trace, START,END or :FUNCTION,
;; then the file, as git's -L reads them.
(define (%read-file-trace question)
  (let* ([repository (git-mode:current-repository)]
         [file (ask:line-with-candidates "File: " (git:tracked-files repository "HEAD") #f)]
         [trace (ask:line "Trace: ")])
    (string-append trace ":" file)))

(define (%number-reader question) (number->string (ask:number "Limit number of commits: ")))

(define (%line-reader prompt) (lambda (question) (ask:line prompt)))

(define (%argument-groups)
  (list
    (list "Commit limiting"
          (transient:valued-switch "- n" "Limit number of commits" "-n" %number-reader)
          (transient:valued-switch "- A" "Limit to author" "--author=" (lambda (question) (git-mode:read-author "Limit to author: ")))
          (transient:at-level 7 (transient:valued-switch "= s" "Limit to commits since" "--since=" (%line-reader "Limit to commits since: ")))
          (transient:at-level 7 (transient:valued-switch "= u" "Limit to commits until" "--until=" (%line-reader "Limit to commits until: ")))
          (transient:valued-switch "- F" "Search messages" "--grep=" (%line-reader "Search messages: "))
          (transient:at-level 7 (transient:switch "- i" "Search case-insensitive" "--regexp-ignore-case"))
          (transient:at-level 7 (transient:switch "- I" "Invert search pattern" "--invert-grep"))
          (transient:valued-switch "- G" "Search changes" "-G" (%line-reader "Search changes: "))
          (transient:valued-switch "- S" "Search occurrences" "-S" (%line-reader "Search occurrences: "))
          (transient:valued-switch "- L" "Trace line evolution" "-L" %read-file-trace)
          (transient:at-level 7 (transient:switch "= m" "Omit merges" "--no-merges"))
          (transient:at-level 7 (transient:switch "= p" "First parent" "--first-parent")))
    (list "History simplification"
          (transient:switch "- D" "Simplify by decoration" "--simplify-by-decoration")
          (transient:valued-switch "- -" "Limit to files" "-- " (%line-reader "Limit to file,s: "))
          (transient:switch "- f" "Follow renames when showing single-file log" "--follow")
          (transient:at-level 6 (transient:switch "/ s" "Only commits changing given paths" "--sparse"))
          (transient:at-level 7 (transient:switch "/ d" "Only selected commits plus meaningful history" "--dense"))
          (transient:at-level 7 (transient:switch "/ a" "Only commits existing directly on ancestry path" "--ancestry-path"))
          (transient:at-level 6 (transient:switch "/ f" "Do not prune history" "--full-history"))
          (transient:at-level 7 (transient:switch "/ m" "Prune some history" "--simplify-merges")))
    (list "Commit ordering"
          (transient:switches "- o" "Order commits by" "--~a-order" '("topo" "author-date" "date"))
          (transient:switch "- r" "Reverse order" "--reverse"))
    (list "Formatting"
          (transient:switch "- g" "Show graph" "--graph")
          (transient:switch "- c" "Show graph in color" "--color")
          (transient:switch "- d" "Show refnames" "--decorate")
          (transient:switch "= S" "Show signatures" "--show-signature")
          (transient:switch "- h" "Show header" "++header")
          (transient:switch "- p" "Show diffs" "--patch")
          (transient:switch "- s" "Show diffstats" "--stat"))))

(define (%margin-entries)
  (list (transient:staying-command "L" "Toggle visibility" git-mode:toggle-margin)
        (transient:staying-command "l" "Cycle style" git-mode:cycle-margin-style)
        (transient:staying-command "d" "Toggle details" git-mode:toggle-margin-details)
        (transient:staying-command "x" "Toggle shortstat" git-mode:toggle-margin-shortstat)))

(for-each (lambda (m) (for-each (lambda (group) (apply transient:add! m group)) (%argument-groups))) (list menu arguments-menu))
(transient:add! menu "Log"
  (transient:command "l" (lambda () (if (transient:scope) "current" "HEAD")) current)
  (transient:command "o" "other" other)
  (transient:command "u" "related" related)
  (transient:command "L" "local branches" local-branches)
  (transient:command "b" "all branches" all-branches)
  (transient:command "a" "all references" all)
  (transient:at-level 7 (transient:command "B" "matching branches" matching-branches))
  (transient:at-level 7 (transient:command "T" "matching tags" matching-tags)))
(transient:add! menu "Reflog"
  (transient:command "r" "current" reflog-current)
  (transient:command "O" "other" reflog-other)
  (transient:command "H" "HEAD" reflog-head))
(transient:add! menu "Other" (transient:command "s" "shortlog" show-shortlog-menu))
(transient:add! arguments-menu "Refresh"
  (transient:command "g" "buffer" refresh)
  (transient:command "s" "buffer and set defaults" set-and-refresh))
(apply transient:add! arguments-menu "Margin" (%margin-entries))
(transient:add! arguments-menu "Toggle" (transient:command "b" "buffer lock" git-mode:toggle-lock))
(transient:add! section-arguments-menu "Arguments"
  (transient:valued-switch "- n" "Limit number of commits" "-n" %number-reader)
  (transient:switches "- o" "Order commits by" "--~a-order" '("topo" "author-date" "date"))
  (transient:switch "- g" "Show graph" "--graph")
  (transient:switch "- c" "Show graph in color" "--color")
  (transient:switch "- d" "Show refnames" "--decorate"))
(transient:add! section-arguments-menu "Refresh"
  (transient:command "g" "buffer" refresh-sections)
  (transient:command "s" "buffer and set defaults" set-and-refresh-sections))
(apply transient:add! section-arguments-menu "Margin" (%margin-entries))
(transient:add! shortlog-menu "Arguments"
  (transient:switch "- n" "Sort by number of commits" "--numbered")
  (transient:switch "- s" "Show commit count summary only" "--summary")
  (transient:switch "- e" "Show email addresses" "--email")
  (transient:valued-switch "- g" "Group commits by" "--group="
                           (lambda (question) (ask:line-with-candidates "Group commits by: " '("author" "committer" "trailer:")))))
(transient:add! shortlog-menu "Shortlog"
  (transient:command "s" "since" shortlog-since)
  (transient:command "r" "range" shortlog-range))
(transient:add! git-mode:dispatch-menu #f
  (transient:command "l" "Log" show-menu)
  (transient:command "L" "Log (change)" show-section-arguments-menu)
  (transient:command "Y" "Cherries" cherry))
(keys:bind! git-mode:keymap "l" show-menu)
(keys:bind! git-mode:keymap "L" show-section-arguments-menu)
(keys:bind! git-mode:keymap "Y" cherry)
(keys:bind! select-keymap "." select-pick)
(keys:bind! select-keymap "e" select-pick)
(keys:bind! select-keymap "C-c C-c" select-pick)
(keys:bind! select-keymap "q" select-quit)
(keys:bind! select-keymap "C-c C-k" select-quit)
(keys:bind! select-keymap "C-c C-b" keys:undefined)
(keys:bind! select-keymap "C-c C-f" keys:undefined)
(keys:bind! keymap "+" double-limit)
(keys:bind! keymap "-" half-limit)
(keys:bind! keymap "=" toggle-limit)
(keys:bind! keymap "j" move-to-revision)
(keys:bind! keymap "q" quit)
(keys:bind! keymap "C-c C-n" move-to-parent)
(keys:bind! keymap "C-c C-b" git-mode:back)
(keys:bind! keymap "C-c C-f" git-mode:forward)
(keys:bind! keymap "L" show-arguments-menu)
(keys:bind! reflog-keymap "C-c C-n" keys:undefined)
(keys:bind! reflog-keymap "L" git-mode:show-margin-menu)
(keys:bind! cherry-keymap "q" quit)
(keys:bind! cherry-keymap "L" git-mode:show-margin-menu)
(keys:remap! uncommitted-section-keys git-mode:visit-thing show-uncommitted)
(for-each (lambda (entry) (tables:set! reflog-faces (car entry) (cdr entry)))
          '(("commit" . "git-log.reflog-commit") ("amend" . "git-log.reflog-amend") ("merge" . "git-log.reflog-merge")
            ("checkout" . "git-log.reflog-checkout") ("branch" . "git-log.reflog-checkout") ("reset" . "git-log.reflog-reset")
            ("rebase" . "git-log.reflog-rebase") ("rewritten" . "git-log.reflog-rebase") ("cherry-pick" . "git-log.reflog-cherry-pick")
            ("initial" . "git-log.reflog-commit") ("pull" . "git-log.reflog-remote") ("clone" . "git-log.reflog-remote")
            ("autosave" . "git-log.reflog-commit") ("restart" . "git-log.reflog-reset")))
(tables:set! git-mode:margins mode (git-mode:margin-settings (git-mode:margin-parts shown author) (git-mode:margin-style age) 18))
(tables:set! git-mode:margins reflog-mode (git-mode:margin-settings (git-mode:margin-parts shown) (git-mode:margin-style age) 18))
(tables:set! git-mode:margins cherry-mode (git-mode:margin-settings (git-mode:margin-parts shown author) (git-mode:margin-style age) 18))
(tables:set! git-diff:dwim-targets 'uncommitted %uncommitted-diff)
(hooks:add! summary-highlighters %highlight-squash 0)
(hooks:add! summary-highlighters %highlight-brackets 10)
(hooks:add! ui:section-moved %section-moved)
(tables:set! status-line:segments heading (status-line:left 55))
(tables:set! web:stylesheets 'git-log "git-log/git-log.css")

#!tuna
(import (ui) (system-processes) (processes) (sampler) (charts) (header-line) (buffers) (document) (views) (layout)
        (layout-split) (editing) (keys) (commands) (modes) (ask) (transient) (web) (haml) (hooks) (options) (tables))
;; The options proced:filter and proced:format take these names, so
;; Chez's procedures go by others.
(import (rename (only (chezscheme) filter format) (filter keep) (format formatted)))

(define %self (current-owner))

(define-enumeration direction (ascending descending toggle) %directions)

(define-enumeration %comparison (less equal greater) refinement)

(define-record-type (%attribute %make-attribute attribute?)
  (sealed #t)
  (fields name header value format align order descending? then refine refine-with refine-description))

(tables:define-table %attributes)

(define (%exported-name owner id)
  (if (member owner '((init) (repl)))
      id
      (string->symbol (formatted "~{~a~^/~}:~a" owner id))))

(define (%define-attribute! id header value format align order descending? then refine refine-with description)
  (unless (string? header)
    (assertion-violation 'proced:define-attribute "not a string" header))
  (unless (procedure? value)
    (assertion-violation 'proced:define-attribute "not a procedure" value))
  (for-each
    (lambda (p)
      (unless (or (not p) (procedure? p))
        (assertion-violation 'proced:define-attribute "not a procedure or #f" p)))
    (list format order refine-with))
  (unless (or (not refine) (enum-set-subset? refine (enum-set-universe (refinement))))
    (assertion-violation 'proced:define-attribute "not a proced:refinement set" refine))
  (unless (or (not refine-with) (string? description))
    (assertion-violation 'proced:define-attribute "not a string" description))
  (let ([a (%make-attribute (%exported-name (current-owner) id) header value format align order
                            (and descending? #t) then refine refine-with description)])
    (tables:set! %attributes (%attribute-name a) a)
    a))

(define-syntax define-attribute
  (lambda (x)
    (define (invalid c) (syntax-violation 'proced:define-attribute "invalid clause" x c))
    (syntax-case x ()
      [(_ id clause ...)
       (identifier? #'id)
       (let loop ([clauses #'(clause ...)] [fields '()])
         (define (field name default) (let ([f (assq name fields)]) (if f (cdr f) default)))
         (if (null? clauses)
             (begin
               (unless (assq 'header fields)
                 (syntax-violation 'proced:define-attribute "a header clause is required" x))
               (unless (assq 'value fields)
                 (syntax-violation 'proced:define-attribute "a value clause is required" x))
               (with-syntax ([header (field 'header #f)] [value (field 'value #f)] [format (field 'format #'#f)]
                             [align (datum->syntax #'id (field 'align 'start))] [order (field 'order #'#f)]
                             [descending (field 'descending #'#f)] [(then ...) (field 'then '())]
                             [refine (field 'refine #'#f)] [refine-with (field 'refine-with #'#f)]
                             [description (field 'description #'#f)])
                 #'(define-public id
                     (%define-attribute! 'id header value format 'align order descending (lambda () (list then ...))
                                         refine refine-with description))))
             (let* ([c (car clauses)]
                    [name (syntax-case c () [(k . _) (identifier? #'k) (syntax->datum #'k)] [_ (invalid c)])])
               (when (or (assq name fields) (and (eq? name 'refine-with) (assq 'description fields)))
                 (syntax-violation 'proced:define-attribute "clause given twice" x c))
               (case name
                 [(header value format order descending refine)
                  (syntax-case c () [(_ e) (loop (cdr clauses) (cons (cons name #'e) fields))] [_ (invalid c)])]
                 [(align)
                  (syntax-case c ()
                    [(_ side) (and (identifier? #'side) (memq (syntax->datum #'side) '(start end)))
                     (loop (cdr clauses) (cons (cons 'align (syntax->datum #'side)) fields))]
                    [_ (invalid c)])]
                 [(then) (syntax-case c () [(_ e ...) (loop (cdr clauses) (cons (cons 'then #'(e ...)) fields))])]
                 [(refine-with)
                  (syntax-case c ()
                    [(_ e d) (loop (cdr clauses) (cons* (cons 'refine-with #'e) (cons 'description #'d) fields))]
                    [_ (invalid c)])]
                 [else (invalid c)]))))]
      [_ (syntax-violation 'proced:define-attribute "expected (proced:define-attribute id clause ...)" x)])))

(define (%two-digits n) (if (< n 10) (formatted "0~a" n) (number->string n)))

(define (%time-text seconds)
  (let* ([s (exact (floor seconds))] [days (quotient s 86400)] [hours (quotient (remainder s 86400) 3600)]
         [minutes (quotient (remainder s 3600) 60)] [secs (remainder s 60)])
    (cond
      [(> days 0) (formatted "~a-~a:~a:~a" days (%two-digits hours) (%two-digits minutes) (%two-digits secs))]
      [(> hours 0) (formatted "~a:~a:~a" (%two-digits hours) (%two-digits minutes) (%two-digits secs))]
      [else (formatted "~a:~a" (%two-digits minutes) (%two-digits secs))])))

(define %month-names '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (%start-text seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 (exact (floor seconds))))] [now (current-date)])
    (cond
      [(< (date-year d) (date-year now)) (formatted "  ~a" (date-year d))]
      [(and (= (date-day d) (date-day now)) (= (date-month d) (date-month now)))
       (formatted " ~a:~a" (%two-digits (date-hour d)) (%two-digits (date-minute d)))]
      [else (formatted "~a ~2@a" (vector-ref %month-names (- (date-month d) 1)) (date-day d))])))

;; As Emacs's file-size-human-readable-iec, after GNU ls -lh.
(define (%memory-text bytes)
  (let loop ([size (inexact bytes)] [prefixes '("" "Ki" "Mi" "Gi" "Ti" "Pi" "Ei")])
    (if (and (>= size 1024.0) (pair? (cdr prefixes)))
        (loop (/ size 1024.0) (cdr prefixes))
        (let ([fraction (- size (floor size))])
          (if (and (< size 10) (>= fraction 0.05) (< fraction 0.95))
              (formatted "~,1f ~aB" size (car prefixes))
              (formatted "~a ~aB" (exact (round size)) (car prefixes)))))))

(define (%percent-text share) (formatted "~,1f" (* 100 share)))

(define (%tty-text name)
  (if (and (> (string-length name) 5) (string=? (substring name 0 5) "/dev/"))
      (substring name 5 (string-length name))
      name))

;; A line is a row, so a newline inside an argument shows as ^J, as
;; Emacs's proced-format-args writes it.
(define (%args-text args)
  (let ([text (fold-left (lambda (acc s) (if (string=? acc "") s (string-append acc " " s))) "" args)])
    (let loop ([cs (string->list text)] [acc '()])
      (cond
        [(null? cs) (list->string (reverse acc))]
        [(char=? (car cs) #\newline) (loop (cdr cs) (cons* #\J #\^ acc))]
        [else (loop (cdr cs) (cons (car cs) acc))]))))

(define (%row-args row)
  (let ([args (system-processes:row-args row)])
    (if (null? args) (list (string-append "[" (system-processes:row-comm row) "]")) args)))

(define (%value-text a v)
  (cond
    [(not v) "?"]
    [(%attribute-format a) => (lambda (f) (f v))]
    [(string? v) v]
    [(number? v) (number->string v)]
    [else (formatted "~a" v)]))

(define %tuna-pid (get-process-id))

;; A held program's holder starts outside Tuna's tree and is the
;; program's parent, so it stands for the program as Tuna's.
(define (%started-pids)
  (fold-left (lambda (acc p)
               (let ([pid (processes:pid p)] [holder (processes:holder-pid p)])
                 (let ([acc (if pid (cons (cons pid p) acc) acc)])
                   (if holder (cons (cons holder p) acc) acc))))
             '() (processes:all)))

(define (%ancestry row)
  (let loop ([row row] [acc '()] [seen '()])
    (if (or (not row) (memv (system-processes:row-pid row) seen))
        (reverse acc)
        (let ([pid (system-processes:row-pid row)] [ppid (system-processes:row-ppid row)])
          (loop (and (> ppid 0) (not (= ppid pid)) (system-processes:row ppid))
                (cons pid acc) (cons pid seen))))))

(define (%tuna-row? started row)
  (and (exists (lambda (pid) (or (= pid %tuna-pid) (assv pid started))) (%ancestry row)) #t))

(define (tuna-process? row)
  (unless (system-processes:row? row)
    (assertion-violation 'proced:tuna-process? "not a row" row))
  (%tuna-row? (%started-pids) row))

(define %geteuid (begin (load-shared-object #f) (foreign-procedure "geteuid" () int)))

(define (user-process? row)
  (unless (system-processes:row? row)
    (assertion-violation 'proced:user-process? "not a row" row))
  (eqv? (system-processes:row-euid row) (%geteuid)))

(define (%running? row) (member (system-processes:row-state row) '("R" "r")))

;; A process a command or the user's configuration started names no
;; plugin, so it is Tuna's.
(define (%starter-name owner)
  (if (or (not owner) (member owner '((init) (repl)))) "Tuna" (formatted "~{~a~^/~}" owner)))

(define (%buffer-name row)
  (let ([started (%started-pids)])
    (let loop ([pids (%ancestry row)])
      (cond
        [(null? pids) ""]
        [(assv (car pids) started)
         => (lambda (e)
              (let ([b (processes:buffer (cdr e))])
                (if (and b (buffers:live? b)) (buffers:name b) (%starter-name (processes:starter (cdr e))))))]
        [(= (car pids) %tuna-pid) "Tuna"]
        [else (loop (cdr pids))]))))

(define (%children-of rows pid)
  (let ([by-parent (make-eqv-hashtable)])
    (for-each
      (lambda (r)
        (let ([ppid (system-processes:row-ppid r)])
          (unless (= ppid (system-processes:row-pid r))
            (hashtable-update! by-parent ppid (lambda (l) (cons r l)) '()))))
      (reverse rows))
    (let loop ([pending (list pid)] [acc '()])
      (if (null? pending)
          (reverse acc)
          (let ([kids (hashtable-ref by-parent (car pending) '())])
            (loop (append (map system-processes:row-pid kids) (cdr pending))
                  (cons (car pending) acc)))))))

(define (%parents-of rows pid)
  (let ([by-pid (make-eqv-hashtable)])
    (for-each (lambda (r) (hashtable-set! by-pid (system-processes:row-pid r) r)) rows)
    (let loop ([pid pid] [acc '()])
      (let ([r (hashtable-ref by-pid pid #f)])
        (if (not r)
            acc
            (let ([ppid (system-processes:row-ppid r)])
              (if (or (= ppid pid) (memv ppid acc) (memv pid acc))
                  (cons pid acc)
                  (loop ppid (cons pid acc)))))))))

(define (%family-rows rows pids)
  (keep (lambda (r) (memv (system-processes:row-pid r) pids)) rows))

(define (%refine-children row rows) (%family-rows rows (%children-of rows (system-processes:row-pid row))))

(define (%refine-parents row rows) (%family-rows rows (%parents-of rows (system-processes:row-pid row))))

(define-attribute euid (header "EUID") (value system-processes:row-euid) (align end) (order <) (then pid)
  (refine (refinement equal)))
(define-attribute user (header "User") (value system-processes:row-user) (order string<?) (then pid)
  (refine (refinement equal)))
(define-attribute egid (header "EGID") (value system-processes:row-egid) (align end) (order <) (then euid pid)
  (refine (refinement equal)))
(define-attribute group (header "Group") (value system-processes:row-group) (order string<?) (then user pid)
  (refine (refinement equal)))
(define-attribute comm (header "Command") (value system-processes:row-comm) (order string<?) (then pid)
  (refine (refinement equal)))
(define-attribute state (header "Stat") (value system-processes:row-state) (order string<?) (then pid)
  (refine (refinement equal)))
(define-attribute ppid (header "PPID") (value system-processes:row-ppid) (align end) (order <) (then pid)
  (refine-with %refine-parents "refine to process parents"))
(define-attribute pgrp (header "PGrp") (value system-processes:row-pgrp) (align end) (order <) (then euid pid)
  (refine (refinement equal)))
(define-attribute sess (header "Sess") (value system-processes:row-sess) (align end) (order <) (then pid)
  (refine (refinement equal)))
(define-attribute ttname (header "TTY") (value system-processes:row-ttname) (format %tty-text) (order string<?)
  (then pid) (refine (refinement equal)))
(define-attribute tpgid (header "TPGID") (value system-processes:row-tpgid) (align end) (order <) (then pid)
  (refine (refinement equal)))
(define-attribute minflt (header "MinFlt") (value system-processes:row-minflt) (align end) (order <) (then pid)
  (refine (refinement equal greater)))
(define-attribute majflt (header "MajFlt") (value system-processes:row-majflt) (align end) (order <) (then pid)
  (refine (refinement equal greater)))
(define-attribute cminflt (header "CMinFlt") (value system-processes:row-cminflt) (align end) (order <) (then pid)
  (refine (refinement equal greater)))
(define-attribute cmajflt (header "CMajFlt") (value system-processes:row-cmajflt) (align end) (order <) (then pid)
  (refine (refinement equal greater)))
(define-attribute utime (header "UTime") (value system-processes:row-utime) (format %time-text) (align end) (order <)
  (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute stime (header "STime") (value system-processes:row-stime) (format %time-text) (align end) (order <)
  (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute time (header "Time") (value system-processes:row-time) (format %time-text) (align end) (order <)
  (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute cutime (header "CUTime") (value system-processes:row-cutime) (format %time-text) (align end)
  (order <) (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute cstime (header "CSTime") (value system-processes:row-cstime) (format %time-text) (align end)
  (order <) (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute ctime (header "CTime") (value system-processes:row-ctime) (format %time-text) (align end)
  (order <) (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute pri (header "Pr") (value system-processes:row-pri) (align end) (order <) (descending #t) (then pid)
  (refine (refinement equal greater)))
(define-attribute nice (header "Ni") (value system-processes:row-nice) (align end) (order <) (descending #t) (then pid)
  (refine (refinement less equal)))
(define-attribute thcount (header "THCount") (value system-processes:row-thcount) (align end) (order <)
  (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute start (header "Start") (value system-processes:row-start) (format %start-text) (order <) (then pid)
  (refine (refinement less equal)))
(define-attribute vsize (header "VSize") (value system-processes:row-vsize) (format %memory-text) (align end)
  (order <) (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute rss (header "RSS") (value system-processes:row-rss) (format %memory-text) (align end) (order <)
  (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute etime (header "ETime") (value system-processes:row-etime) (format %time-text) (align end)
  (order <) (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute cpu (header "%CPU") (value system-processes:row-cpu-usage) (format %percent-text) (align end)
  (order <) (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute average-cpu (header "Avg%CPU") (value system-processes:row-cpu-average) (format %percent-text)
  (align end) (order <) (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute memory (header "%Mem") (value system-processes:row-memory-share) (format %percent-text) (align end)
  (order <) (descending #t) (then pid) (refine (refinement equal greater)))
(define-attribute cgroup (header "CGroup") (value system-processes:row-cgroup) (order string<?) (then pid)
  (refine (refinement equal)))
(define-attribute buffer (header "Buffer") (value %buffer-name) (order string<?) (then pid)
  (refine (refinement equal)))
(define-attribute args (header "Args") (value %row-args) (format %args-text)
  (order (lambda (a b) (string<? (%args-text a) (%args-text b)))) (then pid) (refine (refinement equal)))
(define-attribute pid (header "PID") (value system-processes:row-pid) (align end) (order <)
  (refine-with %refine-children "refine to process children"))
(define-attribute tree (header "Tree") (value (lambda (row) #f)))

(define (%attributes? v) (and (list? v) (for-all attribute? v)))

(define (%labelled? valid?)
  (lambda (v) (and (list? v) (for-all (lambda (e) (and (pair? e) (string? (car e)) (valid? (cdr e)))) v))))

(define (%all-rows row) #t)

(define (%user-running? row) (and (user-process? row) (%running? row) #t))

(define (%all-running? row) (and (%running? row) #t))

(define %short (list user pid tree cpu memory start time args))

(options:define-option filters
  (list (cons "user" user-process?) (cons "user-running" %user-running?) (cons "all" %all-rows)
        (cons "all-running" %all-running?) (cons "tuna" tuna-process?))
  (%labelled? procedure?)
  "The filters proced:choose-filter offers, pairs of a label and a predicate of a row.")

(options:define-option filter user-process? (lambda (v) (or (not v) (procedure? v)))
  "A predicate of a row: the rows a proced buffer shows; #f for every row, as Emacs's nil. Set locally by proced:choose-filter.")

(options:define-option formats
  (list (cons "short" %short)
        (cons "medium" (list user pid tree cpu memory vsize rss ttname state start time buffer args))
        (cons "long" (list user euid group pid tree pri nice cpu memory vsize rss ttname state start time buffer args))
        (cons "verbose"
              (list user euid group egid pid ppid tree pgrp sess pri nice cpu average-cpu memory state thcount vsize rss
                    ttname tpgid minflt majflt cminflt cmajflt start time utime stime ctime cutime cstime etime cgroup
                    buffer args)))
  (%labelled? %attributes?)
  "The formats proced:choose-format offers, pairs of a label and a list of attributes.")

(options:define-option format %short %attributes?
  "The attributes a proced buffer shows, in order. Set locally by proced:choose-format.")

(options:define-option sort (list cpu) %attributes?
  "The attributes rows sort by, the first deciding; ties go to its own tie order, then the pid. Set locally.")

(options:define-option descending? #t boolean?
  "Whether the first attribute of proced:sort sorts descending. Set locally.")

(options:define-option tree? #f boolean?
  "Whether a proced buffer shows its rows as a tree, each under its parent. Set locally by proced:toggle-tree.")

(options:define-option goal-attribute args (lambda (v) (or (not v) (attribute? v)))
  "The attribute whose cell point goes to after moving and marking, and on a new list, or #f for none.")

(options:define-option cut-to-view? #f boolean?
  "Whether each row is cut, its last column ending in …, to the width of the view showing the list, so no row runs past the view's edge. Set locally.")

(options:define-option detail-strip? #f boolean?
  "Whether proced:describe-process in this list shows the process in a strip above the list, which keeps the selection, rather than in a buffer of its own. Set locally.")

(options:define-option auto-update? #t boolean?
  "Whether a drawn proced buffer takes every reading; off, the list holds still while readings go on.")

(define (%interval-changed seconds) (%follow-drawing! #f))

(options:define-option interval 2 (lambda (v) (and (real? v) (finite? v) (positive? v)))
  "Seconds between readings while a proced buffer is drawn." %interval-changed)

(options:define-option signals
  (list (cons "HUP" "(1.  Hangup)") (cons "INT" "(2.  Terminal interrupt)") (cons "QUIT" "(3.  Terminal quit)")
        (cons "ABRT" "(6.  Process abort)") (cons "KILL" "(9.  Kill - cannot be caught or ignored)")
        (cons "ALRM" "(14. Alarm Clock)") (cons "TERM" "(15. Termination)")
        (cons "CHLD" "(Child process terminated, stopped, or continued)")
        (cons "CONT" "(Continue executing, if stopped)") (cons "PIPE" "(Write on a pipe with no one to read it)")
        (cons "SEGV" "(Invalid memory reference)") (cons "STOP" "(Stop executing / pause - cannot be caught or ignored)")
        (cons "TSTP" "(Terminal stop / pause)") (cons "TTIN" "(Background process attempting read)")
        (cons "TTOU" "(Background process attempting write)") (cons "USR1" "(User-defined signal 1)")
        (cons "USR2" "(User-defined signal 2)"))
  (%labelled? string?)
  "The signals proced:send-signal offers, pairs of a name and a description.")

(hooks:define-hook updated "Called with a proced buffer after each rewrite of its rows.")

(hooks:define-hook after-signal "Called with no arguments after proced:send-signal and proced:renice.")

(hooks:define-hook mode-hook "Called in each buffer that turns on proced:mode.")

(tables:define-table keymap "Keys in proced buffers.")

(tables:define-table header-keymap "Keys on a column's name in a proced buffer's header line.")

(modes:define-major-mode mode (parent modes:special) (lighter "Proced") (keymap keymap) (hook mode-hook) (plugin-only #t))

(buffers:define-layer cells (priority 0))

(buffers:define-layer %faces (priority -10))

;; Marks, refinements, omissions and folds are kept here, not in the
;; text, so a reading that rewrites the text keeps them.
(define-record-type %list
  (sealed #t)
  (fields buffer (mutable snapshot) (mutable entries) (mutable columns) (mutable header) (mutable marks)
          (mutable refinements) (mutable omitted) (mutable folded) (mutable take) (mutable pending-pid) (mutable text)))

(define-record-type %entry
  (sealed #t)
  (fields row depth hidden))

(define-record-type %column
  (sealed #t)
  (fields attribute start width))

;; A list holds its buffer, which a weak table's value would keep alive.
(define %lists (make-ephemeron-eq-hashtable))

(define (%make-state! b)
  (eq-hashtable-set! %lists b
    (make-%list b '() '#() '() "" (make-eqv-hashtable) '() (make-eqv-hashtable) (make-eqv-hashtable) #f #f #f)))

(define (%list-of b)
  (and (buffers:buffer? b) (eq? (modes:major-mode b) mode) (eq-hashtable-ref %lists b #f)))

(define (%lists-live)
  (keep %list-of (buffers:all)))

(define (%check-list who b)
  (unless (%list-of b)
    (assertion-violation who "not a proced buffer" b))
  (%list-of b))

(define (%current-list who)
  (let ([view (views:current)])
    (unless (and view (views:buffer view) (%list-of (views:buffer view)))
      (assertion-violation who "not in a proced buffer"))
    (%list-of (views:buffer view))))

(transient:define-menu menu "The commands of a proced buffer, by what they do." (title "Proced"))

(commands:define-command (show-menu)
  "Shows proced:menu for the list at point."
  (transient:show! menu (%list-buffer (%current-list 'proced:show-menu))))

(define (%value a row) ((%attribute-value a) row))

;; A row whose value is #f sorts last whatever the direction, so order
;; never sees #f.
(define (%compare a descending? r1 r2)
  (let ([v1 (%value a r1)] [v2 (%value a r2)] [less? (%attribute-order a)])
    (cond
      [(and (not v1) (not v2)) 'equal]
      [(not v1) 'after]
      [(not v2) 'before]
      [(less? v1 v2) (if descending? 'after 'before)]
      [(less? v2 v1) (if descending? 'before 'after)]
      [else 'equal])))

(define (%sort-scheme attributes first-descending?)
  (cond
    [(null? attributes) '()]
    [(null? (cdr attributes))
     (cons (cons (car attributes) first-descending?)
           (map (lambda (a) (cons a (%attribute-descending? a)))
                (keep %attribute-order ((%attribute-then (car attributes))))))]
    [else (cons (cons (car attributes) first-descending?)
                (map (lambda (a) (cons a (%attribute-descending? a))) (keep %attribute-order (cdr attributes))))]))

(define (%sorted rows attributes first-descending?)
  (let ([scheme (%sort-scheme (keep %attribute-order attributes) first-descending?)])
    (if (null? scheme)
        rows
        (list-sort
          (lambda (r1 r2)
            (let loop ([scheme scheme])
              (if (null? scheme)
                  (< (system-processes:row-pid r1) (system-processes:row-pid r2))
                  (case (%compare (caar scheme) (cdar scheme) r1 r2)
                    [(before) #t]
                    [(after) #f]
                    [else (loop (cdr scheme))]))))
          rows))))

(define (%refined rows refinements)
  (fold-left
    (lambda (rows r)
      (let* ([a (car r)] [pid (cdr r)] [at (find (lambda (row) (= pid (system-processes:row-pid row))) rows)])
        (cond
          [(not at) rows]
          [(%attribute-refine-with a) => (lambda (f) (f at rows))]
          [else
           (let ([ref (%value a at)] [accepted (%attribute-refine a)] [less? (%attribute-order a)])
             (if (not ref)
                 rows
                 (keep (lambda (row)
                           (let ([v (%value a row)])
                             (enum-set-member?
                               (cond
                                 [(not v) 'greater]
                                 [(less? v ref) 'less]
                                 [(less? ref v) 'greater]
                                 [else 'equal])
                               accepted)))
                         rows)))])))
    rows refinements))

(define (%tree-entries rows folded)
  (let ([shown (make-eqv-hashtable)] [children (make-eqv-hashtable)])
    (for-each (lambda (r) (hashtable-set! shown (system-processes:row-pid r) #t)) rows)
    (for-each
      (lambda (r)
        (let ([ppid (system-processes:row-ppid r)] [pid (system-processes:row-pid r)])
          (when (and (not (= ppid pid)) (hashtable-ref shown ppid #f))
            (hashtable-update! children ppid (lambda (l) (cons r l)) '()))))
      (reverse rows))
    (let ([roots (keep (lambda (r) (let ([ppid (system-processes:row-ppid r)])
                                       (or (= ppid (system-processes:row-pid r)) (not (hashtable-ref shown ppid #f)))))
                         rows)])
      (define (size r)
        (fold-left (lambda (n c) (+ n 1 (size c))) 0 (hashtable-ref children (system-processes:row-pid r) '())))
      (define (walk r depth acc)
        (let ([pid (system-processes:row-pid r)])
          (if (hashtable-ref folded pid #f)
              (cons (make-%entry r depth (size r)) acc)
              (fold-left (lambda (acc c) (walk c (+ depth 1) acc))
                         (cons (make-%entry r depth 0) acc)
                         (hashtable-ref children pid '())))))
      (reverse (fold-left (lambda (acc r) (walk r 0 acc)) '() roots)))))

(define (%holds-text? row text)
  (let ([line (string-downcase (%args-text (%row-args row)))] [text (string-downcase text)])
    (let ([n (string-length text)])
      (let loop ([i 0])
        (and (<= (+ i n) (string-length line))
             (or (string=? text (substring line i (+ i n))) (loop (+ i 1))))))))

(define (%built-entries l)
  (buffers:with-buffer (%list-buffer l)
    (let* ([accept (or (filter) %all-rows)]
           [text (%list-text l)]
           [rows (keep (lambda (r) (and (accept r) (not (hashtable-ref (%list-omitted l) (system-processes:row-pid r) #f))
                                        (or (not text) (%holds-text? r text))))
                         (%list-snapshot l))]
           [rows (%refined rows (%list-refinements l))]
           [rows (%sorted rows (sort) (descending?))])
      (if (tree?)
          (%tree-entries rows (%list-folded l))
          (map (lambda (r) (make-%entry r 0 0)) rows)))))

;; Under an active region a reading keeps the rows' order and adds none,
;; so the region covers the rows it covered.
(define (%held-entries l built)
  (let ([by-pid (make-eqv-hashtable)])
    (for-each (lambda (e) (hashtable-set! by-pid (system-processes:row-pid (%entry-row e)) e)) built)
    (fold-right
      (lambda (old acc)
        (let ([e (hashtable-ref by-pid (system-processes:row-pid (%entry-row old)) #f)])
          (if e (cons (make-%entry (%entry-row e) (%entry-depth old) (%entry-hidden old)) acc) acc)))
      '() (vector->list (%list-entries l)))))

(define (%format-shown)
  (if (tree?) (format) (remq tree (format))))

(define (%tree-text e)
  (string-append (make-string (%entry-depth e) #\space) (number->string (%entry-depth e))
                 (if (> (%entry-hidden e) 0) (formatted "+~a" (%entry-hidden e)) "")))

(define (%cell-text a e)
  (if (eq? a tree) (%tree-text e) (%value-text a (%value a (%entry-row e)))))

(define (%pad text width align)
  (let ([n (- width (string-length text))])
    (cond
      [(<= n 0) text]
      [(eq? align 'end) (string-append (make-string n #\space) text)]
      [else (string-append text (make-string n #\space))])))

(define (%trimmed s)
  (let loop ([n (string-length s)])
    (if (and (> n 0) (char=? (string-ref s (- n 1)) #\space)) (loop (- n 1)) (substring s 0 n))))

;; Each column is as wide as its widest cell or its name, as Emacs's
;; proced-format pads a field; a last left-aligned column takes no
;; padding, so a long command line adds no trailing spaces.
(define (%layout attributes entries)
  (let loop ([as attributes] [start 2] [acc '()])
    (if (null? as)
        (reverse acc)
        (let* ([a (car as)]
               [width (fold-left (lambda (w e) (max w (string-length (%cell-text a e))))
                                 (string-length (%attribute-header a)) entries)])
          (loop (cdr as) (+ start width 1) (cons (make-%column a start width) acc))))))

(define (%last-unpadded? columns c)
  (and (eq? c (car (last-pair columns))) (eq? (%attribute-align (%column-attribute c)) 'start)))

(define (%line-text columns e mark?)
  (%trimmed
    (apply string-append (if mark? "* " "  ")
      (let loop ([cs columns] [acc '()])
        (if (null? cs)
            (reverse acc)
            (let* ([c (car cs)] [a (%column-attribute c)] [text (%cell-text a e)]
                   [cell (if (%last-unpadded? columns c) text (%pad text (%column-width c) (%attribute-align a)))])
              (loop (cdr cs) (cons (if (null? (cdr cs)) cell (string-append cell " ")) acc))))))))

(define (%header-text columns)
  (%trimmed
    (apply string-append "  "
      (map (lambda (c)
             (let ([a (%column-attribute c)])
               (string-append (if (%last-unpadded? columns c)
                                  (%attribute-header a)
                                  (%pad (%attribute-header a) (%column-width c) (%attribute-align a)))
                              " ")))
           columns))))

(define (%refine-title a)
  (cond
    [(%attribute-refine-with a) (formatted "mouse-2, RET: ~a" (%attribute-refine-description a))]
    [(%attribute-refine a)
     => (lambda (accepted)
          (formatted "mouse-2, RET: refine by attribute ~a ~a" (%attribute-header a)
                  (apply string (map (lambda (c) (if (enum-set-member? c accepted) #\+ #\-)) '(less equal greater)))))]
    [else #f]))

(define (%share a row)
  (let ([v (and (or (eq? a cpu) (eq? a memory)) (%value a row))])
    (and v (inexact (max 0 (min 1 v))))))

(define (%row-start doc i) (if (= i 0) 1 (document:line-start doc (+ i 1))))

(define (%cell-spans columns entries start-of end-of)
  (let loop ([i 0] [es entries] [acc '()])
    (if (null? es)
        (reverse acc)
        (let ([e (car es)] [line (start-of i)] [line-end (end-of i)])
          (loop (+ i 1) (cdr es)
                (fold-left
                  (lambda (acc c)
                    (let* ([a (%column-attribute c)] [row (%entry-row e)] [text (%cell-text a e)]
                           [n (string-length text)]
                           [offset (if (and (eq? (%attribute-align a) 'end) (not (%last-unpadded? columns c)))
                                       (max 0 (- (%column-width c) n)) 0)]
                           [from (+ line (%column-start c) offset)])
                      ;; As Emacs, an unknown value's ? carries no attribute.
                      (if (or (= n 0) (>= from line-end) (and (not (eq? a tree)) (not (%value a row))))
                          acc
                          (cons (list from (min line-end (+ from n))
                                      (append (list (cons 'proced-attribute (%attribute-name a))
                                                    (cons 'proced-pid (system-processes:row-pid row)))
                                              (let ([t (%refine-title a)]) (if t (list (cons 'title t)) '()))
                                              (let ([s (%share a row)]) (if s (list (cons 'proced-share s)) '()))))
                                acc))))
                  acc columns))))))

(define (%face-spans l entries start-of)
  (let ([marks (%list-marks l)] [started (%started-pids)])
    (let loop ([i 0] [es entries] [acc '()])
      (if (null? es)
          (reverse acc)
          (let* ([row (%entry-row (car es))] [line (start-of i)]
                 [acc (if (%tuna-row? started row)
                          (cons (list (+ line 2) (- (start-of (+ i 1)) 1) (list (cons 'face 'proced.tuna))) acc)
                          acc)]
                 [acc (if (hashtable-ref marks (system-processes:row-pid row) #f)
                          (cons (list line (+ line 1) (list (cons 'face 'proced.mark))) acc)
                          acc)])
            (loop (+ i 1) (cdr es) acc))))))

;; A rewrite replaces the whole text, so each cursor's point and mark are
;; kept as the pid, attribute and offset in the cell, or the column off
;; every cell.
(define-record-type %place
  (sealed #t)
  (fields index pid attribute offset column))

(define (%place-at l doc p)
  (let* ([entries (%list-entries l)] [line (document:line doc p)] [i (- line 1)])
    (if (>= i (vector-length entries))
        (make-%place i #f #f 0 0)
        (let* ([column (- p (%row-start doc i))]
               [c (find (lambda (c) (<= (%column-start c) column (+ (%column-start c) (%column-width c))))
                        (%list-columns l))])
          (make-%place i (system-processes:row-pid (%entry-row (vector-ref entries i)))
                       (and c (%column-attribute c)) (if c (- column (%column-start c)) 0) column)))))

(define (%line-end doc i) (- (%row-start doc (+ i 1)) 1))

(define (%position-of l doc place)
  (let* ([entries (%list-entries l)] [count (vector-length entries)]
         [by-pid (and (%place-pid place)
                      (let loop ([i 0])
                        (cond
                          [(= i count) #f]
                          [(= (system-processes:row-pid (%entry-row (vector-ref entries i))) (%place-pid place)) i]
                          [else (loop (+ i 1))])))]
         [i (or by-pid (min (%place-index place) count))])
    (if (>= i count)
        (- (document:length doc) 1)
        (let* ([start (%row-start doc i)] [end (%line-end doc i)]
               [c (and (%place-attribute place)
                       (find (lambda (c) (eq? (%column-attribute c) (%place-attribute place))) (%list-columns l)))])
          (min end (+ start (if c (+ (%column-start c) (min (%place-offset place) (%column-width c))) (%place-column place))))))))

(define (%save-places l b)
  (let ([doc (buffers:document b)])
    (map (lambda (view)
           (cons view
                 (map (lambda (cursor)
                        (list cursor (%place-at l doc (views:cursor-point cursor))
                              (let ([m (views:cursor-mark cursor)]) (and m (%place-at l doc m)))))
                      (views:cursors view))))
         (views:showing b))))

(define (%restore-places! l b saved)
  (let ([doc (buffers:document b)])
    (for-each
      (lambda (v)
        (for-each
          (lambda (c)
            (when (memq (car c) (views:cursors (car v)))
              (views:set-cursor! (car c) (%position-of l doc (cadr c))
                                 (and (caddr c) (%position-of l doc (caddr c))))))
          (cdr v)))
      saved)))

(define (%goal-position l doc i)
  (let* ([entries (%list-entries l)] [count (vector-length entries)])
    (if (>= i count)
        (- (document:length doc) 1)
        (let* ([start (%row-start doc i)]
               [goal (buffers:with-buffer (%list-buffer l) (goal-attribute))]
               [c (and goal (find (lambda (c) (eq? (%column-attribute c) goal)) (%list-columns l)))])
          (min (%line-end doc i) (+ start (if c (%column-start c) 2)))))))

(define (%filter-label)
  (let ([e (and (filter) (find (lambda (e) (eq? (cdr e) (filter))) (filters)))])
    (and e (car e))))

(define (%mode-name)
  (string-append "Proced"
                 (let ([label (%filter-label)]) (if label (string-append ": " label) ""))
                 (if (pair? (sort))
                     (string-append " by " (if (descending?) "-" "+") (%attribute-header (car (sort))))
                     "")))

(define (%region? cursor)
  (let ([mark (views:cursor-mark cursor)]) (and mark (not (= mark (views:cursor-point cursor))))))

(define (%region-active? b)
  (exists (lambda (view) (exists %region? (views:cursors view))) (views:showing b)))

;; A command that changes the list ends every region over it, as any
;; change to an Emacs buffer deactivates the mark.
;; The list's edits are silent, which editing's own rule passes over.
(define (%end-regions! b)
  (for-each editing:clear-marks! (views:showing b)))

;; A rewrite auto-update takes keeps the order while a region is active,
;; so the region keeps its rows; one a command asked for sorts.
(define (%rewrite! l kind)
  (let* ([b (%list-buffer l)]
         [first? (= 0 (vector-length (%list-entries l)))]
         [built (%built-entries l)]
         [entries (if (and (eq? kind 'auto) (%region-active? b)) (%held-entries l built) built)]
         [saved (%save-places l b)])
    (buffers:with-buffer b
      (let* ([columns (%layout (%format-shown) entries)]
             [width (and (cut-to-view?) (%view-width b))]
             [marks (%list-marks l)]
             [shown (make-eqv-hashtable)])
        (for-each (lambda (e) (hashtable-set! shown (system-processes:row-pid (%entry-row e)) #t)) entries)
        (let-values ([(pids flags) (hashtable-entries marks)])
          (vector-for-each (lambda (pid flag) (unless (hashtable-ref shown pid #f) (hashtable-delete! marks pid))) pids flags))
        (let ([text (apply string-append
                      (map (lambda (e)
                             (string-append (%cut-line (%line-text columns e (hashtable-ref marks (system-processes:row-pid (%entry-row e)) #f))
                                                       width)
                                            "\n"))
                           entries))])
          (buffers:with-read-only-inhibited b
            (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) text)))
        (%list-entries-set! l (list->vector entries))
        (%list-columns-set! l columns)
        (%list-header-set! l (%header-text columns))
        (let* ([doc (buffers:document b)] [n (document:length doc)] [start-of (lambda (i) (%row-start doc i))])
          (buffers:set-spans! (buffers:layer b cells) 0 n (%cell-spans columns entries start-of (lambda (i) (%line-end doc i))))
          (buffers:set-spans! (buffers:layer b %faces) 0 n (%face-spans l entries start-of)))
        (let ([name (%mode-name)])
          (call-as-owner %self (lambda () (options:set-local! modes:mode-name name))))))
    (%restore-places! l b saved)
    (when (eq? kind 'command) (%end-regions! b))
    (when first?
      (let ([doc (buffers:document b)])
        (for-each (lambda (view) (views:set-point! view (%goal-position l doc 0))) (views:showing b))))
    (let ([pid (%list-pending-pid l)] [doc (buffers:document b)])
      (when pid
        (let ([i (let loop ([i 0])
                   (cond
                     [(= i (vector-length (%list-entries l))) #f]
                     [(= pid (system-processes:row-pid (%entry-row (vector-ref (%list-entries l) i)))) i]
                     [else (loop (+ i 1))]))])
          (when i
            (%list-pending-pid-set! l #f)
            (for-each (lambda (view) (views:set-point! view (%goal-position l doc i))) (views:showing b))))))
    (updated b)))

(define (%rebuild! l) (%rewrite! l 'command))

(define (%view-width b)
  (exists (lambda (view)
            (let ([c (views:leading-client view)])
              (and c (layout:view-node view)
                   (let-values ([(columns rows) (views:body-size view c)]) columns))))
          (views:showing b)))

(define (%cut-line text width)
  (if (and width (> (string-length text) width))
      (string-append (substring text 0 (max 0 (- width 1))) "…")
      text))

(define (%drawn-lists) (keep views:drawn? (append (%lists-live) (%process-buffers-live))))

;; The want is the plugin's whoever changes what is drawn, as an option's
;; change runs as the module that set it, so the last list hidden takes
;; it back.
(define (%follow-drawing! killed)
  (call-as-owner %self (lambda () (%want-while-drawn! killed))))

(define (%want-while-drawn! killed)
  (let ([drawn (remq killed (%drawn-lists))])
    (if (null? drawn)
        (sampler:unwant system-processes:source)
        (begin
          (sampler:want system-processes:source (interval))
          (for-each
            (lambda (b)
              (let ([l (%list-of b)] [p (%process-of b)])
                (when (or (and l (%list-take l)) (and p (not (%process-read? p))))
                  (sampler:read-now! system-processes:source))))
            drawn)))))

(define (%drawn-ranges-changed view buffer)
  (when (or (%list-of buffer) (%process-of buffer)) (%follow-drawing! #f)))

(define (%killed b)
  (when (%list-of b)
    (eq-hashtable-delete! %lists b)
    (%follow-drawing! b))
  (let ([p (%process-of b)])
    (when p
      (let ([key (%process-key p)])
        (when key (call-as-owner %self (lambda () (system-processes:unwatch (%process-row p))))))
      (eq-hashtable-delete! %processes b)
      (%follow-drawing! b))))

;; A reading under way when the mark is set started before what the
;; command did, so the mark waits for the reading after it.
(define (%take-next! l)
  (%list-take-set! l (if (sampler:reading? system-processes:source) 'after-current 'next))
  (when (and (views:drawn? (%list-buffer l)) (sampler:interval system-processes:source))
    (sampler:read-now! system-processes:source)))

(define (%cold? rows)
  (and (pair? rows) (not (exists system-processes:row-cpu-usage rows))))

(define (%take-reading! rows)
  (for-each
    (lambda (b)
      (let ([l (%list-of b)] [drawn? (views:drawn? b)])
        (cond
          [(eq? (%list-take l) 'after-current)
           (%list-take-set! l 'next)
           (when (and drawn? (sampler:interval system-processes:source))
             (sampler:read-now! system-processes:source))]
          [(not drawn?) (void)]
          [(and (%cold? rows) (> (vector-length (%list-entries l)) 0)) (void)]
          [(%list-take l)
           (%list-take-set! l #f)
           (%list-snapshot-set! l rows)
           (%rewrite! l 'command)]
          [(buffers:with-buffer b (auto-update?))
           (%list-snapshot-set! l rows)
           (%rewrite! l 'auto)])))
    (%lists-live)))

;; The hook runs inside the reading's masked delivery, which is kept
;; short, so the rewrites run in a task of their own.
(define (%reading-arrived)
  (let ([rows (system-processes:rows)])
    (spawn-task (lambda (restore) (%take-reading! rows) (%follow-processes! rows)))))

(define (make-list name)
  (let ([b (buffers:make name "")])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    ;; While another list or plugin keeps the source read, its rows are
    ;; of the last interval, which a new list shows at once.
    (let ([l (%list-of b)])
      (when (sampler:interval system-processes:source)
        (%list-snapshot-set! l (system-processes:rows))
        (%rebuild! l))
      b)))

(define (%set-up-list)
  (%make-state! (buffers:current))
  (options:set-local! views:wrap-lines #f buffers:revert-function refresh))

(define (%displayed)
  (let* ([b (or (buffers:find "*Proced*") (make-list "*Proced*"))] [view (layout:display-buffer b)])
    (%take-next! (%list-of b))
    view))

(define (%keys-of command)
  (let ([keys (keys:where-is (web:current-client) command)])
    (if (pair? keys) (car keys) (formatted "M-x ~a" (commands:command-name command)))))

(commands:define-command (show)
  "Shows *Proced*, the machine's processes, making it when there is none, selects its view and takes the next reading."
  (if (commands:prefix-argument)
      (display)
      (let ([view (%displayed)])
        (layout:select! view)
        (views:with-view view
          (ask:message (formatted "Type ~a to quit, ~a for the menu" (%keys-of layout:quit-view) (%keys-of show-menu)))))))

(commands:define-command (display)
  "Shows *Proced* as proced:show does, leaving the selected view selected, and says nothing."
  (%displayed)
  (void))

(define (%read-pid)
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (cond
      [(and b (%list-of b)) (system-processes:row-pid (%row-at-point 'proced:show-process))]
      [(and b (%process-of b)) (%process-pid (%process-of b))]
      [else (ask:number "Show process: ")])))

(commands:define-command (show-process [pid (%read-pid)])
  "Shows *Proced* as proced:show does, with point on PID's row, clearing the filter, refinements and omissions that hide it."
  (unless (and (fixnum? pid) (> pid 0))
    (assertion-violation 'proced:show-process "not a process id" pid))
  (let* ([view (%displayed)] [b (views:buffer view)] [l (%list-of b)])
    (layout:select! view)
    (unless (exists (lambda (e) (= pid (system-processes:row-pid (%entry-row e)))) (vector->list (%list-entries l)))
      (buffers:with-buffer b (options:set-local! filter #f))
      (%list-refinements-set! l '())
      (%list-omitted-set! l (make-eqv-hashtable)))
    (%list-pending-pid-set! l pid)
    (%rebuild! l)))

(define (%row-index view)
  (let* ([l (%list-of (views:buffer view))] [doc (buffers:document (views:buffer view))]
         [i (- (document:line doc (views:point view)) 1)])
    (and (< i (vector-length (%list-entries l))) i)))

(define (%row-at-point who)
  (let* ([view (views:current)] [l (%current-list who)] [i (%row-index view)])
    (unless i
      (error who "No process at point"))
    (%entry-row (vector-ref (%list-entries l) i))))

(define (marked-rows buffer)
  (let ([p (%process-of buffer)])
    (if p
        (let ([row (%process-row p)]) (if row (list row) '()))
        (%marked-list-rows buffer))))

(define (%marked-list-rows buffer)
  (let* ([l (%check-list 'proced:marked-rows buffer)] [entries (vector->list (%list-entries l))]
         [marked (keep (lambda (e) (hashtable-ref (%list-marks l) (system-processes:row-pid (%entry-row e)) #f)) entries)])
    (map %entry-row
         (cond
           [(pair? marked) marked]
           [else
            (let ([view (find (lambda (v) (and v (eq? (views:buffer v) buffer))) (cons (views:current) (views:showing buffer)))])
              (let ([i (and view (%row-index view))])
                (if i (list (vector-ref (%list-entries l) i)) '())))]))))

(define (%check-count who n)
  (unless (and (integer? n) (exact? n))
    (assertion-violation who "not an exact integer" n)))

(define (%move-rows! who n)
  (let* ([view (views:current)] [l (%current-list who)] [count (vector-length (%list-entries l))])
    (if (buffers:with-buffer (%list-buffer l) (goal-attribute))
        (editing:move-cursors! who view n
          (lambda (cursor doc lo hi)
            (let* ([i (min count (- (document:line doc (views:cursor-point cursor)) 1))] [to (+ i n)])
              (values (if (or (< to 0) (> to count))
                          (views:cursor-point cursor)
                          (%goal-position l doc to))
                      #f))))
        (editing:move-cursors! who view n (editing:line-motion-target view n)))))

(commands:define-command (next-line [n (commands:prefix-number)])
  "Moves each cursor N rows down, to the row's cell of proced:goal-attribute."
  (%check-count 'proced:next-line n)
  (%move-rows! 'proced:next-line n))

(commands:define-command (previous-line [n (commands:prefix-number)])
  "Moves each cursor N rows up, to the row's cell of proced:goal-attribute."
  (%check-count 'proced:previous-line n)
  (%move-rows! 'proced:previous-line (- n)))

(define (%set-mark! l i mark?)
  (let* ([b (%list-buffer l)] [doc (buffers:document b)] [start (%row-start doc i)]
         [pid (system-processes:row-pid (%entry-row (vector-ref (%list-entries l) i)))])
    (if mark?
        (hashtable-set! (%list-marks l) pid #t)
        (hashtable-delete! (%list-marks l) pid))
    (buffers:with-read-only-inhibited b
      (buffers:replace! b start (+ start 1) (if mark? "*" " ")))
    (buffers:set-spans! (buffers:layer b %faces) start (+ start 1)
      (if mark? (list (list start (+ start 1) (list (cons 'face 'proced.mark)))) '()))
    (%end-regions! b)))

(define (%marked? l i)
  (hashtable-ref (%list-marks l) (system-processes:row-pid (%entry-row (vector-ref (%list-entries l) i))) #f))

(define (%change-marks! l indexes mark?)
  (fold-left (lambda (n i) (if (eq? (and (%marked? l i) #t) mark?) n (begin (%set-mark! l i mark?) (+ n 1)))) 0 indexes))

(define (%iota from to) (if (>= from to) '() (cons from (%iota (+ from 1) to))))

(define (%mark-rows! who n mark?)
  (%check-count who n)
  (let* ([view (views:current)] [l (%current-list who)] [count (vector-length (%list-entries l))]
         [doc (buffers:document (%list-buffer l))] [i (- (document:line doc (views:point view)) 1)])
    (cond
      [(>= i count) (void)]
      [(>= n 0)
       (let ([to (min count (+ i n))])
         (%change-marks! l (%iota i to) mark?)
         (views:set-point! view (%goal-position l doc to)))]
      [else
       (let ([from (max 0 (+ i n))])
         (%change-marks! l (%iota from i) mark?)
         (views:set-point! view (%goal-position l doc from)))])))

(commands:define-command (mark [n (commands:prefix-number)])
  "Marks the row at point and moves to the next, N times; a negative N marks the rows above."
  (%mark-rows! 'proced:mark n #t))

(commands:define-command (unmark [n (commands:prefix-number)])
  "Unmarks the row at point and moves to the next, N times; a negative N unmarks the rows above."
  (%mark-rows! 'proced:unmark n #f))

(commands:define-command (unmark-backward [n (commands:prefix-number)])
  "Unmarks the row above and moves to it, N times."
  (%mark-rows! 'proced:unmark-backward (- n) #f))

(define (%count-text n) (if (= n 1) "1 process" (formatted "~a processes" n)))

(define (%region-indexes view l)
  (let ([mark (views:mark view)])
    (and (%region? (car (views:cursors view)))
         (let* ([doc (buffers:document (%list-buffer l))] [point (views:point view)]
                [from (- (document:line doc (min mark point)) 1)]
                [end (max mark point)] [last (- (document:line doc end) 1)]
                [last (if (and (> last from) (= end (%row-start doc last))) (- last 1) last)])
           (%iota from (min (+ last 1) (vector-length (%list-entries l))))))))

(define (%mark-all! who mark?)
  (let* ([view (views:current)] [l (%current-list who)]
         [n (%change-marks! l (or (%region-indexes view l) (%iota 0 (vector-length (%list-entries l)))) mark?)])
    (ask:message (formatted "~a ~a" (if mark? "Marked" "Unmarked") (%count-text n)))))

(commands:define-command (mark-all)
  "Marks every row, or the rows the region touches, and says how many it changed."
  (%mark-all! 'proced:mark-all #t))

(commands:define-command (unmark-all)
  "Unmarks every row, or the rows the region touches, and says how many it changed."
  (%mark-all! 'proced:unmark-all #f))

(commands:define-command (toggle-marks)
  "Unmarks the marked rows and marks the others."
  (let ([l (%current-list 'proced:toggle-marks)])
    (for-each (lambda (i) (%set-mark! l i (not (%marked? l i)))) (%iota 0 (vector-length (%list-entries l))))))

(define (%mark-family! who pid omit? family)
  (let* ([l (%current-list who)] [entries (vector->list (%list-entries l))] [rows (map %entry-row entries)]
         [pids (let ([all (family rows pid)]) (if omit? (remv pid all) all))]
         [indexes (keep (lambda (i) (memv (system-processes:row-pid (list-ref rows i)) pids)) (%iota 0 (length rows)))])
    (for-each (lambda (i) (unless (%marked? l i) (%set-mark! l i #t))) indexes)
    (ask:message (formatted "Marked ~a" (%count-text (length indexes))))))

(commands:define-command (mark-children [pid (system-processes:row-pid (%row-at-point 'proced:mark-children))]
                                        [prefix (commands:prefix-argument)])
  "Marks the row of PID and each row descending from it; with PREFIX, not PID's own."
  (%mark-family! 'proced:mark-children pid prefix %children-of))

(commands:define-command (mark-parents [pid (system-processes:row-pid (%row-at-point 'proced:mark-parents))]
                                       [prefix (commands:prefix-argument)])
  "Marks the row of PID and each of its ancestors among the rows; with PREFIX, not PID's own."
  (%mark-family! 'proced:mark-parents pid prefix %parents-of))

(define (%read-filter)
  (let ([answer (ask:line-with-candidates "Filter: " (map car (filters)))])
    (if (string=? answer "") #f answer)))

(commands:define-command (choose-filter [label (%read-filter)])
  "Shows the rows the filter LABEL of proced:filters accepts, or every row for #f."
  (let* ([l (%current-list 'proced:choose-filter)]
         [predicate (cond
                      [(not label) #f]
                      [(assoc label (filters)) => cdr]
                      [else (errorf 'proced:choose-filter "No filter named ~a" label)])])
    (buffers:with-buffer (%list-buffer l)
      (unless (eq? predicate (filter))
        (options:set-local! filter predicate)
        (%rebuild! l)))))

(define (%cell-at view p)
  (let ([spans (keep (lambda (s) (<= (car s) p (- (cadr s) 1)))
                       (buffers:spans (buffers:layer (views:buffer view) cells) p (+ p 1)))])
    (and (pair? spans) (caddr (car spans)))))

(commands:define-command (refine [event (keys:command-event)])
  "Narrows the rows by the cell at point, after moving point to EVENT's place when a click ran it, with that attribute's refinement."
  (let ([view (if (and event (keys:event? event) (views:posn-view (keys:event-end event)))
                  (views:posn-view (keys:event-end event))
                  (views:current))])
    (when (and event (keys:event? event) (views:posn-point (keys:event-end event)))
      (views:set-point! view (views:posn-point (keys:event-end event))))
    (let* ([l (%check-list 'proced:refine (views:buffer view))] [cell (%cell-at view (views:point view))]
           [a (and cell (tables:ref %attributes (cdr (assq 'proced-attribute cell)) #f))])
      (if (and a (or (%attribute-refine a) (%attribute-refine-with a)))
          (begin
            (%list-refinements-set! l (append (%list-refinements l) (list (cons a (cdr (assq 'proced-pid cell))))))
            (%rebuild! l))
          (ask:message "No refiner defined here.")))))

(define (%omit-count)
  (let ([p (commands:prefix-argument)])
    (and p (commands:prefix-number))))

(commands:define-command (omit [n (%omit-count)])
  "Removes from the list the marked rows, or N rows from point, backward when negative, or the rows in the region; they stay out until g."
  (let* ([view (views:current)] [l (%current-list 'proced:omit)] [count (vector-length (%list-entries l))]
         [doc (buffers:document (%list-buffer l))] [i (- (document:line doc (views:point view)) 1)]
         [indexes (cond
                    [(%region-indexes view l) => values]
                    [(not n) (keep (lambda (i) (%marked? l i)) (%iota 0 count))]
                    [(>= i count) '()]
                    [(> n 0) (%iota i (min count (+ i n)))]
                    [else (%iota (max 0 (+ i n)) i)])])
    (for-each (lambda (i) (hashtable-set! (%list-omitted l) (system-processes:row-pid (%entry-row (vector-ref (%list-entries l) i))) #t))
              indexes)
    (unless (null? indexes)
      (%rebuild! l)
      (views:set-point! view (%goal-position l (buffers:document (%list-buffer l))
                                             (- (document:line (buffers:document (%list-buffer l)) (views:point view)) 1))))
    (ask:message (formatted "Omitted ~a" (%count-text (length indexes))))))

(define (%prefix-direction)
  (let ([p (commands:prefix-argument)])
    (cond
      [(not p) (direction toggle)]
      [(< (commands:prefix-number) 0) (direction descending)]
      [else (direction ascending)])))

(define (%attribute-named name)
  (find (lambda (a) (string=? name (symbol->string (%attribute-name a)))) (map cdr (tables:entries %attributes))))

(define (%read-sort-attribute)
  (let ([answer (ask:line-with-candidates "Sort attribute: "
                  (map (lambda (a) (symbol->string (%attribute-name a)))
                       (keep %attribute-order (map cdr (tables:entries %attributes)))))])
    (cond
      [(string=? answer "") #f]
      [(%attribute-named answer) => values]
      [else (errorf 'proced:sort-by "No attribute named ~a" answer)])))

(define (%sort-by! l a dir)
  (buffers:with-buffer (%list-buffer l)
    (cond
      [(not a) (options:set-local! sort '())]
      [else
       (unless (%attribute-order a)
         (assertion-violation 'proced:sort-by "an attribute that does not sort" a))
       (options:set-local! descending?
         (case dir
           [(toggle) (if (equal? (sort) (list a)) (not (descending?)) (%attribute-descending? a))]
           [(descending) #t]
           [else #f]))
       (options:set-local! sort (list a))]))
  (%rebuild! l))

(define (%check-direction who dir)
  (unless (memq dir '(ascending descending toggle))
    (assertion-violation who "not a proced:direction" dir)))

(commands:define-command (sort-by [attribute (%read-sort-attribute)] [dir (%prefix-direction)])
  "Sorts the rows by ATTRIBUTE in the direction DIR, or leaves them unsorted for #f."
  (unless (or (not attribute) (attribute? attribute))
    (assertion-violation 'proced:sort-by "not an attribute or #f" attribute))
  (%check-direction 'proced:sort-by dir)
  (%sort-by! (%current-list 'proced:sort-by) attribute dir))

(commands:define-command (sort-by-cpu [dir (%prefix-direction)])
  "Sorts the rows by %CPU, as proced:sort-by does."
  (sort-by cpu dir))

(commands:define-command (sort-by-memory [dir (%prefix-direction)])
  "Sorts the rows by %Mem, as proced:sort-by does."
  (sort-by memory dir))

(commands:define-command (sort-by-pid [dir (%prefix-direction)])
  "Sorts the rows by process id, as proced:sort-by does."
  (sort-by pid dir))

(commands:define-command (sort-by-start [dir (%prefix-direction)])
  "Sorts the rows by start time, as proced:sort-by does."
  (sort-by start dir))

(commands:define-command (sort-by-time [dir (%prefix-direction)])
  "Sorts the rows by CPU time, as proced:sort-by does."
  (sort-by time dir))

(commands:define-command (sort-by-user [dir (%prefix-direction)])
  "Sorts the rows by user, as proced:sort-by does."
  (sort-by user dir))

;; The header line is drawn in the layout, so a click on it runs with the
;; layout's buffer current; the view comes from the clicked atom.
(commands:define-command (sort-by-header [event (keys:command-event)])
  "Sorts the rows of the view whose header line was clicked by the attribute of the name clicked, toggling the direction."
  (unless (keys:event? event)
    (assertion-violation 'proced:sort-by-header "not an event" event))
  (let* ([posn (keys:event-start event)] [node (views:posn-node posn)]
         [view (and node (layout:part-view node))] [l (and view (%list-of (views:buffer view)))]
         [part (views:posn-part posn)] [a (and (string? part) (%attribute-named part))])
    (if (and l a (%attribute-order a))
        (%sort-by! l a (direction toggle))
        (ask:message "No sorter defined here."))))

(define (%read-text)
  (let ([answer (ask:line "Filter text: ")])
    (if (string=? answer "") #f answer)))

(commands:define-command (filter-text [text (%read-text)])
  "Keeps the rows whose command line holds TEXT, ignoring case, beside proced:filter, across readings; #f keeps every row."
  (unless (or (not text) (string? text))
    (assertion-violation 'proced:filter-text "not a string or #f" text))
  (let ([l (%current-list 'proced:filter-text)])
    (%list-text-set! l text)
    (%rebuild! l)))

(commands:define-command (invert-sort)
  "Reverses the direction the rows sort in."
  (let ([l (%current-list 'proced:invert-sort)])
    (buffers:with-buffer (%list-buffer l) (options:set-local! descending? (not (descending?))))
    (%rebuild! l)))

(define (%prefix-switch current)
  (let ([p (commands:prefix-argument)])
    (if p (> (commands:prefix-number) 0) (not current))))

(commands:define-command (toggle-tree [on? (%prefix-switch (tree?))])
  "Shows the rows as a tree when ON?, each under its parent, and as a list otherwise."
  (let ([l (%current-list 'proced:toggle-tree)])
    (buffers:with-buffer (%list-buffer l) (options:set-local! tree? (and on? #t)))
    (%rebuild! l)
    (ask:message (formatted "Proced process tree display ~a" (if on? "enabled" "disabled")))))

(commands:define-command (toggle-subtree)
  "In tree view, hides the descendants of the row at point, or shows them again."
  (let* ([l (%current-list 'proced:toggle-subtree)] [row (%row-at-point 'proced:toggle-subtree)]
         [pid (system-processes:row-pid row)] [folded (%list-folded l)])
    (unless (buffers:with-buffer (%list-buffer l) (tree?))
      (error 'proced:toggle-subtree "Not in tree view"))
    (if (hashtable-ref folded pid #f)
        (hashtable-delete! folded pid)
        (hashtable-set! folded pid #t))
    (%rebuild! l)))

(define (%read-format)
  (ask:choice "Format: " (map (lambda (e) (cons (car e) (car e))) (formats))))

(commands:define-command (choose-format [label (%read-format)])
  "Shows the attributes of the format LABEL of proced:formats; with a prefix argument, also takes the next reading at once."
  (let* ([l (%current-list 'proced:choose-format)]
         [e (or (assoc label (formats)) (errorf 'proced:choose-format "No format named ~a" label))])
    (buffers:with-buffer (%list-buffer l)
      (unless (equal? (cdr e) (format))
        (options:set-local! format (cdr e))
        (%rebuild! l)))
    (when (commands:prefix-argument) (%take-next! l))))

;; The names over the targets are the list's, plain, as Emacs copies its
;; header without properties, so a click there sorts no list.
(define %marked-headers (make-weak-eq-hashtable))

(define (%row-line l row)
  (let* ([doc (buffers:document (%list-buffer l))] [entries (%list-entries l)]
         [i (let loop ([i 0]) (if (= (system-processes:row-pid (%entry-row (vector-ref entries i))) (system-processes:row-pid row))
                                   i (loop (+ i 1))))]
         [start (%row-start doc i)])
    (string-append "  " (buffers:text-between doc (+ start 2) (%line-end doc i)))))

(define (%show-targets header lines thunk)
  (let ([b (or (buffers:find " *Marked Processes*")
               (let ([b (buffers:make " *Marked Processes*" "")])
                 (buffers:set-read-only! b #t)
                 (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
                 b))])
    (buffers:with-read-only-inhibited b
      (buffers:replace! b 1 (- (document:length (buffers:document b)) 1)
        (fold-left (lambda (acc s) (string-append acc "\n" s)) (car lines) (cdr lines))))
    (eq-hashtable-set! %marked-headers b header)
    (layout:show-while b thunk)))

;; A process buffer has no list to copy its line from, so its line is
;; formatted as a list of one would show it.
(define (%targets who)
  (let* ([view (views:current)] [b (and view (views:buffer view))] [p (and b (%process-of b))])
    (if p
        (let ([rows (marked-rows b)])
          (when (null? rows) (error who "No process at point"))
          (buffers:with-buffer b
            (let* ([entries (map (lambda (r) (make-%entry r 0 0)) rows)] [columns (%layout (%format-shown) entries)])
              (values (%header-text columns) (map (lambda (e) (%line-text columns e #f)) entries) rows))))
        (let* ([l (%current-list who)] [rows (marked-rows (%list-buffer l))])
          (when (null? rows) (error who "No process at point"))
          (values (%list-header l) (map (lambda (row) (%row-line l row)) rows) rows)))))

(define (%signal-of answer)
  (let ([n (string->number answer)])
    (if (and n (fixnum? n) (> n 0)) n (string->symbol (string-downcase answer)))))

(define (%read-signal)
  (let-values ([(header lines rows) (%targets 'proced:send-signal)])
    (let ([answer (%show-targets header lines
                    (lambda ()
                      (ask:line-with-candidates
                        (formatted "Send signal [~a] (default TERM): " (%count-text (length rows)))
                        (map (lambda (e) (vector (car e) (cdr e))) (signals))
                        "TERM")))])
      (values (%signal-of answer) rows))))

(define (%row-label row) (formatted "~a (~a)" (system-processes:row-pid row) (system-processes:row-comm row)))

(define (%reason c)
  (cond
    [(not (message-condition? c)) (formatted "~s" c)]
    [(and (format-condition? c) (irritants-condition? c)) (apply formatted (condition-message c) (condition-irritants c))]
    [else (condition-message c)]))

;; Each target is tried alone, so one failure leaves the others done.
(define (%for-each-target rows act!)
  (let ([failures '()])
    (for-each
      (lambda (row)
        (guard (c [(not (cancelled? c)) (set! failures (cons (cons row (%reason c)) failures))])
          (unless (act! row)
            (set! failures (cons (cons row "gone") failures)))))
      rows)
    (reverse failures)))

(define (%failure-text action noun rows failures)
  (formatted "~a: ~a of ~a ~a~a failed: ~{~a~^; ~}" action (length failures) (length rows) noun
          (if (= 1 (length rows)) "" "s")
          (map (lambda (f) (formatted "~a: ~a" (%row-label (car f)) (cdr f))) failures)))

(define (%after-signal!)
  (after-signal)
  (for-each (lambda (b) (%take-next! (%list-of b))) (%lists-live)))

(define (%check-rows who rows)
  (unless (and (list? rows) (for-all system-processes:row? rows))
    (assertion-violation who "not a list of rows" rows)))

(commands:define-command (send-signal [(signal rows) (%read-signal)])
  "Sends SIGNAL, a name such as term or a number, to each of ROWS, the marked rows or the row at point, and says how it went."
  (unless (or (symbol? signal) (and (fixnum? signal) (> signal 0)))
    (assertion-violation 'proced:send-signal "not a signal name or number" signal))
  (%check-rows 'proced:send-signal rows)
  (let ([failures (%for-each-target rows (lambda (row) (system-processes:signal! row signal)))])
    (ask:message
      (if (null? failures)
          (formatted "Sent signal to ~a" (%count-text (length rows)))
          (%failure-text (formatted "Signal ~a" (if (symbol? signal) (string-upcase (symbol->string signal)) signal))
                         "signal" rows failures))))
  (%after-signal!))

(define (%read-nice)
  (let-values ([(header lines rows) (%targets 'proced:renice)])
    (values (%show-targets header lines (lambda () (ask:number "New priority: "))) rows)))

;; As setpriority clamps a nice value to the range it takes.
(define (%clamped-nice n)
  (unless (and (real? n) (integer? n))
    (assertion-violation 'proced:renice "not an integer" n))
  (max -20 (min 19 (exact n))))

(commands:define-command (renice [(nice rows) (%read-nice)])
  "Sets the nice value of each of ROWS, the marked rows or the row at point, to NICE, and says how it went."
  (%check-rows 'proced:renice rows)
  (let* ([nice (%clamped-nice nice)]
         [failures (%for-each-target rows (lambda (row) (system-processes:set-priority! row nice)))])
    (ask:message
      (if (null? failures)
          (formatted "Reniced ~a" (%count-text (length rows)))
          (%failure-text (formatted "Renice ~a" nice) "renice" rows failures))))
  (%after-signal!))

(commands:define-command (refresh)
  "Takes the next reading at once, and drops the refinements, omissions and folded subtrees."
  (let ([l (%current-list 'proced:refresh)])
    (%list-refinements-set! l '())
    (%list-omitted-set! l (make-eqv-hashtable))
    (%list-folded-set! l (make-eqv-hashtable))
    (%take-next! l)))

(commands:define-command (toggle-auto-update [on? (%prefix-switch (auto-update?))])
  "Makes the buffer take every reading when ON?, and hold its list still otherwise."
  (let ([l (%current-list 'proced:toggle-auto-update)])
    (buffers:with-buffer (%list-buffer l) (options:set-local! auto-update? (and on? #t)))
    (ask:message (formatted "Proced auto update ~a" (if on? "enabled" "disabled")))))

;; One process: who it is, its figures now and charts of its history.
;; Its figures and charts are drawn from the newest row and from metrics
;; at each screen, so a reading edits nothing; only the identity block is
;; text, written again when its text changes.

(hooks:define-hook process-mode-hook "Called in each buffer that turns on proced:process-mode.")

(tables:define-table process-keymap "Keys in process buffers.")

(modes:define-major-mode process-mode (parent modes:special) (lighter "Process") (keymap process-keymap)
  (hook process-mode-hook) (plugin-only #t))

(define %process-group "process")

(define-record-type %process
  (sealed #t)
  (fields buffer pid (mutable row) (mutable ended) (mutable identity) (mutable read?) (mutable charts-at)))

(define (%process-key p)
  (let ([row (%process-row p)])
    (and row (cons (system-processes:row-pid row) (system-processes:row-boot-start row)))))

;; A process buffer holds its buffer, which a weak table's value would
;; keep alive.
(define %processes (make-ephemeron-eq-hashtable))

(define (%process-of b) (and (buffers:buffer? b) (eq-hashtable-ref %processes b #f)))

(define (%process-buffers-live) (keep %process-of (buffers:all)))

(define (%process-name pid) (formatted "*Process: ~a*" pid))

;; Where a process is shown above its list, as btop's box, its charts sit
;; side by side, each named with its series, and its facts beside them
;; when the strip is wide enough for them.
(options:define-option process-strip? #f boolean?
  "Whether a view draws its process buffer as a strip: the charts side by side with their keys, and the facts beside them. Set in a view.")

(define %facts-columns 84)

(define (%strip? view) (views:with-view view (process-strip?)))

(define (%strip-columns view)
  (let ([c (views:leading-client view)])
    (if c (let-values ([(columns rows) (views:body-size view c)]) (or columns %facts-columns)) %facts-columns)))

(define (%draw-process-root node view)
  (if (%strip? view)
      (haml (:article.proced-process.proced-strip ([data-body-cells] [data-facts (>= (%strip-columns view) %facts-columns)])
              (views:draw-children view node)))
      (haml (:article.proced-process (views:draw-children view node)))))

(define (%draw-identity node view)
  (haml (:div.proced-process-identity (views:draw-children view node))))

(define (%entry-html label . contents)
  (haml (:div.proced-process-entry (:dt.proced-process-label label) (:dd.proced-process-value contents))))

(define (%rate-text rate) (string-append (%memory-text rate) "/s"))

(define (%disk-text total rate)
  (if rate (formatted "~a, ~a" (%memory-text total) (%rate-text rate)) (%memory-text total)))

(define (%figures-html p)
  (let ([row (%process-row p)])
    (cond
      [row
       (haml
         (:dl.proced-process-figures
           (%entry-html "State" (or (%process-ended p) (system-processes:row-state row)))
           (%entry-html "Running" (%time-text (system-processes:row-etime row)))
           (%entry-html "CPU" (let ([u (system-processes:row-cpu-usage row)]) (if u (string-append (%percent-text u) "%") "–"))
                        " of a core, " (%time-text (system-processes:row-time row)) " in all")
           (%entry-html "Threads" (number->string (system-processes:row-thcount row)))
           (%entry-html "Nice" (formatted "~a, priority ~a" (system-processes:row-nice row) (system-processes:row-pri row)))
           (%entry-html "Memory" (formatted "~a resident, ~a virtual, ~a%" (%memory-text (system-processes:row-rss row))
                                            (%memory-text (system-processes:row-vsize row))
                                            (%percent-text (or (system-processes:row-memory-share row) 0))))
           (%entry-html "Disk"
             (if (system-processes:row-io-read row)
                 (formatted "read ~a, written ~a" (%disk-text (system-processes:row-io-read row) (system-processes:row-io-read-rate row))
                            (%disk-text (system-processes:row-io-write row) (system-processes:row-io-write-rate row)))
                 "the kernel refuses its counters"))))]
      [(%process-read? p) (haml (:p.proced-process-waiting "No such process"))]
      [else (haml (:p.proced-process-waiting "Waiting for a reading"))])))

(define (%cut text cells)
  (if (<= (string-length text) cells) text (string-append (substring text 0 (max 0 (- cells 1))) "…")))

;; The facts take 1.2 of the strip's 4.2 shares, less their padding; a
;; line is cut to them in its text, so no glyph is cut through.
(define (%facts-cells view) (- (exact (floor (* (%strip-columns view) 12/42))) 3))

(define (%strip-facts-html p cells)
  (let ([row (%process-row p)])
    (if row
        (haml
          (:section.proced-strip-facts
            (:h2.proced-process-chart-title (system-processes:row-comm row) " "
              (:span.proced-strip-muted (number->string (system-processes:row-pid row))))
            (:p.proced-strip-line
              (%cut (formatted "~a · up ~a · ~a" (or (%process-ended p) (system-processes:row-state row))
                               (%time-text (system-processes:row-etime row)) (or (system-processes:row-user row) "")) cells))
            (:p.proced-strip-line
              (%cut (formatted "Parent ~a · threads ~a · nice ~a" (system-processes:row-ppid row)
                               (system-processes:row-thcount row) (system-processes:row-nice row)) cells))
            (:p.proced-strip-line (%cut (%args-text (%row-args row)) cells))))
        (%figures-html p))))

(define (%draw-figures node view)
  (let ([p (%process-of (views:buffer view))])
    (cond
      [(not p) (haml (:dl.proced-process-figures))]
      [(%strip? view) (%strip-facts-html p (%facts-cells view))]
      [else (%figures-html p)])))

(define (%panel-chart b node)
  (let ([e (assv (document:node-start node) (let ([p (%process-of b)]) (if p (%process-charts-at p) '())))])
    (and e (cdr e))))

(define (%draw-chart-panel node view)
  (let ([chart (and (%strip? view) (%panel-chart (views:buffer view) node))])
    (haml (:section.proced-process-chart
            (:h2.proced-process-chart-title (document:node-attribute node 'title ""))
            (when chart (haml (:div.proced-strip-key (charts:series-key chart))))
            (views:draw-children view node)))))

;; A process whose storage counters the kernel refuses can never fill
;; its disk chart, so the chart is not drawn.
(define (%process-shown node view)
  (let* ([p (%process-of (views:buffer view))] [row (and p (%process-row p))]
         [refused? (and row (not (system-processes:row-io-read row)))]
         [strip? (%strip? view)] [facts? (or (not strip?) (>= (%strip-columns view) %facts-columns))]
         [identity-kind (buffers:kind-name (buffers:constructor-kind %identity))]
         [figures-kind (buffers:kind-name (buffers:constructor-kind %figures))] [acc '()])
    (document:for-each-child node (+ 1 (document:node-start node)) (- (document:node-end node) 1)
      (lambda (child at)
        (when (and (document:node? child)
                   (not (and refused? (equal? "Disk" (document:node-attribute child 'title #f))))
                   (not (and strip? (eq? (document:node-kind child) identity-kind)))
                   (not (and (not facts?) (eq? (document:node-kind child) figures-kind))))
          (set! acc (cons child acc)))))
    (reverse acc)))

(buffers:define-kind %process-root (content nodes) (shown %process-shown) (draw %draw-process-root))

(buffers:define-kind %identity (content text) (draw %draw-identity))

(buffers:define-kind %figures (content atom) (draw %draw-figures))

(buffers:define-kind %chart-panel (content nodes) (stops children) (draw %draw-chart-panel))

(commands:define-command (describe-linked [button (ui:pushed-button)])
  "Describes the process the link at point or clicked names."
  (describe-process (document:node-attribute button 'pid #f)))

(ui:define-link %process-link describe-linked)

(commands:define-command (show-starter [button (ui:pushed-button)])
  "Shows the buffer the link at point or clicked names."
  (let ([b (buffers:find (document:node-attribute button 'buffer ""))])
    (when b (layout:select! (layout:display-buffer b)))))

(ui:define-link %buffer-link show-starter)

(define (%row-label-of pid)
  (let ([row (system-processes:row pid)])
    (if row (%process-link (list (cons 'pid pid)) (formatted "~a ~a" pid (system-processes:row-comm row))) (number->string pid))))

(define (%process-of-pid pid)
  (find (lambda (p) (or (eqv? pid (processes:pid p)) (eqv? pid (processes:holder-pid p)))) (processes:all)))

(define (%starter-datums row)
  (let ([started (%started-pids)])
    (let loop ([pids (%ancestry row)])
      (cond
        [(null? pids) '()]
        [(assv (car pids) started)
         => (lambda (e)
              (let ([b (processes:buffer (cdr e))])
                (list "Started by "
                      (if (and b (buffers:live? b))
                          (%buffer-link (list (cons 'buffer (buffers:name b))) (buffers:name b))
                          (%starter-name (processes:starter (cdr e))))
                      "\n")))]
        [(= (car pids) %tuna-pid) (list "Started by Tuna\n")]
        [else (loop (cdr pids))]))))

(define (%holder-datums row)
  (let* ([pid (system-processes:row-pid row)] [p (%process-of-pid pid)])
    (cond
      [(and p (eqv? pid (processes:holder-pid p)) (processes:pid p))
       (list "Holds " (%row-label-of (processes:pid p)) "\n")]
      [(and p (processes:holder-pid p))
       (list "Holder " (%row-label-of (processes:holder-pid p)) "\n")]
      [else '()])))

(define (%identity-datum row)
  (apply %identity '()
    (append
      (list (%args-text (%row-args row)) "\n"
            (formatted "User ~a  Group ~a\n" (or (system-processes:row-user row) (system-processes:row-euid row))
                       (or (system-processes:row-group row) (system-processes:row-egid row)))
            (formatted "Started ~a  Parent " (%start-text (system-processes:row-start row))))
      (let ([ppid (system-processes:row-ppid row)]) (if (> ppid 0) (list (%row-label-of ppid)) (list "none")))
      (list "\n" (formatted "TTY ~a  Cgroup ~a\n" (let ([t (system-processes:row-ttname row)]) (if t (%tty-text t) "none"))
                            (or (system-processes:row-cgroup row) "none")))
      (%starter-datums row)
      (%holder-datums row))))

(define (%chart-panels)
  (map (lambda (title) (%chart-panel (list (cons 'title title)) (charts:atom (list (cons 'group %process-group)))))
       '("CPU" "Memory" "Disk")))

(define (%process-charts labels)
  (list (charts:chart (kind area) (series (lambda () (list (charts:series "CPU" system-processes:cpu-usage labels)))))
        (charts:chart (kind area) (series (lambda () (list (charts:series "resident" system-processes:rss labels)))))
        (charts:chart (series (lambda () (list (charts:series "read" system-processes:io-read-rate labels)
                                               (charts:series "written" system-processes:io-write-rate labels)))))))

(define (%chart-atoms b)
  (let ([doc (buffers:document b)])
    (keep (lambda (p) (let ([t (document:token doc p)])
                        (and (document:node? t) (eq? (document:node-kind t) (buffers:kind-name (buffers:constructor-kind charts:atom))))))
          (iota (document:length doc)))))

;; The identity block is written again only when its text changes, and
;; the charts are set again on their atoms, which a rewrite replaces.
(define (%write-process! p)
  (let* ([b (%process-buffer p)] [row (%process-row p)] [identity (if row (%identity-datum row) (%identity '()))])
    (unless (equal? identity (%process-identity p))
      (%process-identity-set! p identity)
      (buffers:with-read-only-inhibited b
        (buffers:splice! b 0 (document:length (buffers:document b))
          (document:from-datum (apply %process-root '() identity (%figures '()) (%chart-panels)))))
      (when row
        (let ([labels (list (system-processes:row-pid row) (system-processes:row-boot-start row))] [doc (buffers:document b)])
          (for-each (lambda (position chart) (charts:set-chart! b (document:token doc position) chart))
                    (%chart-atoms b) (%process-charts labels))
          (%process-charts-at-set! p
            (map (lambda (position chart) (cons (document:node-start (document:enclosing doc position)) chart))
                 (%chart-atoms b) (%process-charts labels))))))
    (let ([name (cond
                  [(not row) (formatted "Process: ~a" (%process-pid p))]
                  [(%process-ended p) (formatted "Process: ~a (ended)" (system-processes:row-comm row))]
                  [else (formatted "Process: ~a" (system-processes:row-comm row))])])
      (buffers:with-buffer b (options:set-local! modes:mode-name name)))))

(define (%clock-text)
  (let ([d (current-date)])
    (formatted "~a:~a:~a" (%two-digits (date-hour d)) (%two-digits (date-minute d)) (%two-digits (date-second d)))))

;; A buffer takes its process at the first reading that has its pid, and
;; keeps the last row once a reading has it no more. A reading's first
;; after a start has no rates, so a buffer that has a row keeps it.
(define (%follow-process! p rows)
  (let* ([pid (%process-pid p)] [key (%process-key p)] [row (system-processes:row pid)]
         [same? (and row key (equal? (system-processes:row-boot-start row) (cdr key)))])
    (%process-read?-set! p #t)
    (cond
      [(and row (not key))
       (call-as-owner %self (lambda () (system-processes:watch row)))
       (%process-row-set! p row)]
      [same? (unless (and (%cold? rows) (system-processes:row-cpu-usage (%process-row p))) (%process-row-set! p row))]
      [(and key (not (%process-ended p))) (%process-ended-set! p (formatted "Ended ~a" (%clock-text)))])
    (%write-process! p)))

(define (%follow-processes! rows)
  (for-each (lambda (b) (%follow-process! (%process-of b) rows)) (%process-buffers-live)))

(define (%make-process-buffer! pid)
  (let ([b (buffers:make (%process-name pid) (%process-root '() (%identity '()) (%figures '())))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode process-mode b)
    (buffers:set-read-only! b #t)
    (let ([p (make-%process b pid #f #f #f #f '())])
      (eq-hashtable-set! %processes b p)
      (when (sampler:interval system-processes:source)
        (%follow-process! p (system-processes:rows))))
    b))

;; A pid reused by another process names it now, so a buffer bound to the
;; one before lets it go and takes the new one.
(define (%process-buffer! pid)
  (let* ([b (buffers:find (%process-name pid))] [p (and b (%process-of b))])
    (cond
      [(not p) (%make-process-buffer! pid)]
      [(let ([row (system-processes:row pid)] [key (%process-key p)])
         (and row key (not (equal? (system-processes:row-boot-start row) (cdr key)))))
       (call-as-owner %self (lambda () (system-processes:unwatch (%process-row p))))
       (%process-row-set! p #f)
       (%process-ended-set! p #f)
       (%process-identity-set! p #f)
       (%follow-process! p (system-processes:rows))
       b]
      [else b])))

(define (%read-describe-pid)
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (if (and b (%list-of b))
        (system-processes:row-pid (%row-at-point 'proced:describe-process))
        (ask:number "Describe process: "))))

;; While the rows are read, a pid none has is no process; before, the
;; buffer waits for a reading to tell.
(commands:define-command (describe-process [pid (%read-describe-pid)])
  "Shows *Process: PID*, who the process is, its figures now and charts of its history, and selects its view."
  (unless (and (fixnum? pid) (> pid 0))
    (assertion-violation 'proced:describe-process "not a process id" pid))
  (when (and (sampler:interval system-processes:source) (not (system-processes:row pid)))
    (errorf 'proced:describe-process "No process ~a" pid))
  (call-as-owner %self
    (lambda ()
      (let* ([b (%process-buffer! pid)] [view (views:current)] [list (and view (views:buffer view))])
        (cond
          [(and list (%list-of list) (buffers:with-buffer list (detail-strip?)) (layout:view-node view))
           (%show-in-strip! view b)]
          [else (layout:select! (layout:display-buffer b))])
        (%follow-drawing! #f)))))

;; The list's view and the strip above it, while one is open.
(define %strips (make-weak-eq-hashtable))

(define (%strip-of list-view)
  (let ([v (eq-hashtable-ref %strips list-view #f)])
    (and v (layout:view-node v) v)))

;; The strip is eight lines of its font and its status line, about nine
;; of the list's, which must keep six rows of its own; a shorter list
;; shows the process in its own view, as a phone does.
(define %strip-lines 9)
(define %fewest-rows 6)

(define (%room-for-strip? list-view)
  (let ([c (views:leading-client list-view)])
    (or (not c)
        (let-values ([(columns rows) (views:body-size list-view c)])
          (or (not rows) (>= (- rows %strip-lines) %fewest-rows))))))

(define (%close-strip! list-view)
  (let ([strip (%strip-of list-view)])
    (eq-hashtable-delete! %strips list-view)
    (when strip (layout:delete-part! (layout:view-node strip)))))

(define (%show-in-strip! list-view b)
  (let ([strip (%strip-of list-view)])
    (cond
      [(and strip (eq? (views:buffer strip) b)) (%close-strip! list-view)]
      [strip (views:set-buffer! strip b)]
      [(%room-for-strip? list-view)
       (let ([new (views:make b)])
         (views:set-option! new process-strip? #t)
         (layout:add-beside! list-view
                             (vector 'views:view (list (cons 'view (views:id new)) (cons 'buffer (buffers:name b)) (cons 'size 'content)))
                             (layout:direction up)
                             (lambda (parts) (apply layout-split:container (list (cons 'direction 'column)) parts)))
         (eq-hashtable-set! %strips list-view new))]
      [else (views:set-buffer! list-view b)])))

(define (close-strip! list-buffer)
  (unless (%list-of list-buffer) (assertion-violation 'proced:close-strip! "not a proced buffer" list-buffer))
  (for-each %close-strip! (views:showing list-buffer)))

(define (%list-view-of-strip strip)
  (let-values ([(lists strips) (hashtable-entries %strips)])
    (let loop ([i 0])
      (cond
        [(= i (vector-length lists)) #f]
        [(eq? (vector-ref strips i) strip) (vector-ref lists i)]
        [else (loop (+ i 1))]))))

(commands:define-command (quit-process)
  "Closes the strip, in a strip; elsewhere quits the view, as q does."
  (let* ([view (views:current)] [list-view (and view (%list-view-of-strip view))])
    (if list-view
        (begin (%close-strip! list-view) (layout:select! list-view))
        (layout:quit-view))))

(commands:define-command (up)
  "In a strip, describes there the process's parent; in a process buffer, shows the process in *Proced*; in a list with a strip, puts point on the strip's process."
  (let* ([view (views:current)] [b (and view (views:buffer view))] [p (and b (%process-of b))])
    (cond
      [(and p (%list-view-of-strip view))
       => (lambda (list-view)
            (let ([row (%process-row p)])
              (unless row (error 'proced:up "No process"))
              (views:set-buffer! view (call-as-owner %self (lambda () (%process-buffer! (system-processes:row-ppid row)))))
              (%follow-drawing! #f)))]
      [p (show-process (%process-pid p))]
      [(and b (%list-of b) (%strip-of view))
       => (lambda (strip)
            (let ([sp (%process-of (views:buffer strip))] [l (%list-of b)])
              (when sp
                (%list-pending-pid-set! l (%process-pid sp))
                (%rebuild! l))))]
      [else (error 'proced:up "No strip")])))

(commands:define-command (refresh-process)
  "Takes the next reading at once."
  (when (sampler:interval system-processes:source) (sampler:read-now! system-processes:source)))

(define (%set-up-process)
  (options:set-local! buffers:revert-function refresh-process))

(define (%header-title a)
  (let ([descending? (if (and (pair? (sort)) (eq? (car (sort)) a)) (descending?) (%attribute-descending? a))])
    (formatted "mouse-1, mouse-2: sort by attribute ~a~a (~a)" (if descending? "-" "+") (%attribute-header a)
            (if descending? "descending" "ascending"))))

(define (%header-html l)
  (let ([columns (%list-columns l)] [sorted (and (pair? (sort)) (car (sort)))] [mark (views:keymap-mark header-keymap)])
    (haml
      (:span.proced-header
        "  "
        (map (lambda (c)
               (let* ([a (%column-attribute c)]
                      [name (if (%last-unpadded? columns c)
                                (%attribute-header a)
                                (%pad (%attribute-header a) (%column-width c) (%attribute-align a)))])
                 (list
                   (haml (:button ([type "button"] [tabindex "-1"]
                                   [class (if (eq? a sorted) "proced-header-name proced-sorted" "proced-header-name")]
                                   [data-part (symbol->string (%attribute-name a))] [data-keymap mark]
                                   [title (and (%attribute-order a) (%header-title a))])
                           name))
                   (if (eq? c (car (last-pair columns))) "" " "))))
             columns)
        (let ([text (%list-text l)])
          (if text (list "  " (haml (:span.proced-text-filter "/ " text))) ""))))))

(define (show-columns view)
  (unless (views:view? view)
    (assertion-violation 'proced:show-columns "not a view" view))
  (let ([b (views:buffer view)])
    (cond
      [(and b (%list-of b)) => (lambda (l) (and (pair? (%list-columns l)) (%header-html l)))]
      [(and b (eq-hashtable-ref %marked-headers b #f)) => values]
      [else #f])))

(ui:define-segment columns (show show-columns))

(define (%share-attributes share)
  (list (cons "class" "proced-bar") (cons "style" (formatted "--proced-share: ~a" share))))

(hooks:add! mode-hook %set-up-list)
(hooks:add! process-mode-hook %set-up-process)
(hooks:add! views:drawn-ranges-changed %drawn-ranges-changed)
(hooks:add! buffers:killed %killed)
(hooks:add! system-processes:updated %reading-arrived)
(tables:set! header-line:segments columns 50)
(tables:set! views:span-properties 'proced-share %share-attributes)
(tables:set! web:stylesheets 'proced "proced/proced.css")
(transient:add! menu "Mark"
  (transient:command "m" "Mark" mark)
  (transient:command "u" "Unmark" unmark)
  (transient:command "M" "Mark all" mark-all)
  (transient:command "U" "Unmark all" unmark-all)
  (transient:command "t" "Toggle marks" toggle-marks)
  (transient:command "C" "Mark children" mark-children)
  (transient:command "P" "Mark parents" mark-parents))

(transient:add! menu "Filter"
  (transient:command "f" "Filter" choose-filter)
  (transient:command "/" "Filter by text" filter-text)
  (transient:command "o" "Omit" omit))

(transient:add! menu "Sort"
  (transient:command "s c" "By %CPU" sort-by-cpu)
  (transient:command "s m" "By %Mem" sort-by-memory)
  (transient:command "s p" "By PID" sort-by-pid)
  (transient:command "s s" "By start" sort-by-start)
  (transient:command "s t" "By time" sort-by-time)
  (transient:command "s u" "By user" sort-by-user)
  (transient:command "s S" "By attribute" sort-by)
  (transient:command "I" "Invert" invert-sort))

(transient:add! menu "Tree"
  (transient:command "T" "Tree" toggle-tree)
  (transient:command "TAB" "Fold subtree" toggle-subtree))

(transient:add! menu "Signals"
  (transient:command "k" "Send signal" send-signal)
  (transient:command "r" "Renice" renice))

(transient:add! menu "Detail"
  (transient:command "i" "Describe process" describe-process)
  (transient:command "g" "Refresh" refresh))

(transient:add! menu "Format"
  (transient:command "F" "Format" choose-format))

(keys:bind! keymap "n" next-line)
(keys:bind! keymap "SPC" next-line)
(keys:bind! keymap "p" previous-line)
(keys:bind! keymap "S-SPC" previous-line)
(keys:remap! keymap editing:next-line next-line)
(keys:remap! keymap editing:previous-line previous-line)
(keys:bind! keymap "m" mark)
(keys:bind! keymap "d" mark)
(keys:bind! keymap "u" unmark)
(keys:bind! keymap "DEL" unmark-backward)
(keys:bind! keymap "M" mark-all)
(keys:bind! keymap "U" unmark-all)
(keys:bind! keymap "t" toggle-marks)
(keys:bind! keymap "C" mark-children)
(keys:bind! keymap "P" mark-parents)
(keys:bind! keymap "f" choose-filter)
(keys:bind! keymap "RET" refine)
(keys:bind! keymap "<mouse-2>" refine)
(keys:bind! keymap "s c" sort-by-cpu)
(keys:bind! keymap "s m" sort-by-memory)
(keys:bind! keymap "s p" sort-by-pid)
(keys:bind! keymap "s s" sort-by-start)
(keys:bind! keymap "s S" sort-by)
(keys:bind! keymap "s t" sort-by-time)
(keys:bind! keymap "s u" sort-by-user)
(keys:bind! keymap "T" toggle-tree)
(keys:bind! keymap "TAB" toggle-subtree)
(keys:bind! keymap "F" choose-format)
(keys:bind! keymap "o" omit)
(keys:bind! keymap "k" send-signal)
(keys:bind! keymap "x" send-signal)
(keys:bind! keymap "r" renice)
(keys:bind! keymap "i" describe-process)
(keys:bind! keymap "<double-mouse-1>" describe-process)
(keys:bind! process-keymap "k" send-signal)
(keys:bind! process-keymap "x" send-signal)
(keys:bind! process-keymap "r" renice)
(keys:bind! process-keymap "^" up)
(keys:bind! process-keymap "q" quit-process)
(keys:bind! keymap "^" up)
(keys:bind! process-keymap "+" charts:zoom-in)
(keys:bind! process-keymap "-" charts:zoom-out)
(keys:bind! process-keymap "=" charts:reset-window)
(keys:bind! keymap "?" show-menu)
(keys:bind! keymap "h" show-menu)
(keys:bind! keymap "<f1>" show-menu)
(keys:bind! keymap "/" filter-text)
(keys:bind! keymap "<f4>" filter-text)
(keys:bind! keymap "I" invert-sort)
(keys:bind! keymap "<f5>" toggle-tree)
(keys:bind! keymap "<f7>" renice)
(keys:bind! keymap "<f8>" renice)
(keys:bind! keymap "<f9>" send-signal)
(keys:bind! header-keymap "<mouse-1>" sort-by-header)
(keys:bind! header-keymap "<mouse-2>" sort-by-header)
(keys:bind! header-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! header-keymap "<down-mouse-2>" keys:ignore)
(keys:bind! header-keymap "<double-down-mouse-1>" keys:ignore)
(keys:bind! header-keymap "<drag-mouse-1>" keys:ignore)
;; A list's state starts fresh when the module's body runs again, so the
;; lists left from before take theirs again here.
(for-each %make-state! (keep (lambda (b) (eq? (modes:major-mode b) mode)) (buffers:all)))

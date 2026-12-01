#!tuna
(import (processes) (jobs) (buffers) (document) (modes) (json-rpc framing) (json-rpc) (jsonrpc log-lines) (hooks) (options) (tables) (timers) (saved))

(define %self (current-owner))

(options:define-option request-timeout 10 (lambda (v) (and (real? v) (>= v 0)))
  "Seconds jsonrpc:request waits by default.")

(options:define-option events-log-size 2000000 (lambda (v) (and (integer? v) (exact? v) (>= v 0)))
  "How many characters each connection's events log keeps; the oldest lines go first, and with 0 nothing is logged."
  (lambda (size) (%events-log-size-changed size)))

(define-enumeration framing (content-length lines) %framings)

(define-condition-type &ended &error %make-ended ended?
  (status ended-status))

(define-condition-type &timeout &error %make-timeout timeout?
  (method timeout-method))

(tables:define-table events-keymap "Keys in events logs.")

(hooks:define-hook events-mode-hook "Called in each buffer that turns on jsonrpc:events-mode.")

(modes:define-major-mode events-mode
  (parent modes:special)
  (lighter "Events")
  (keymap events-keymap)
  (hook events-mode-hook)
  (plugin-only #t))

(define (%no-revert)
  (options:set-local! buffers:revert-function #f))

(define (%refuse-edits node edit) #f)

(buffers:define-kind %events (consent %refuse-edits))

;; Messages are read and parsed off the main thread, and the events log's
;; lines made there too, since one answer can hold a project's diagnostics
;; or a long completion list. The job is told whether the log is on, so it
;; makes no line the log would drop. A piece's stray bytes are emitted
;; after its bodies, so the events log keeps their order within the piece
;; as well as it can.
(jobs:define-worker (%reader settings emit receive)
  (import (json-rpc framing) (json) (jsonrpc log-lines))
  (define log? (vector-ref settings 1))
  (define from (vector-ref settings 2))
  (define (message-of c)
    (cond
      [(not (message-condition? c)) "not JSON"]
      [(and (format-condition? c) (irritants-condition? c))
       (apply format (condition-message c) (condition-irritants c))]
      [else (condition-message c)]))
  (define (emit-body! x end)
    (emit
      (cond
        [(frame-error? x) (vector 'frame-error end (condition-message x))]
        [else
         (let ([line (and log? (log-line "<-- " (utf8->string x)))])
           (guard (c [(json-error? c) (vector 'not-json end line (message-of c))])
             (vector 'body end line (bytevector->json x))))])))
  (define (stray-lines parts)
    (vector 'stray #f (log-lines "stray: " (apply string-append (map utf8->string (reverse parts))))))
  (define (read-pieces! read-piece! at-end!)
    (let loop ()
      (let ([piece (receive)])
        (case piece
          [(end) (at-end!)]
          [(log-on log-off) (set! log? (eq? piece 'log-on)) (loop)]
          [else (read-piece! (car piece) (cdr piece)) (loop)]))))
  (case (vector-ref settings 0)
    [(content-length)
     (let* ([stray '()]
            [reader (make-frame-reader (lambda (bytes) (when log? (set! stray (cons bytes stray)))))])
       (read-pieces!
         (lambda (bytes end)
           (for-each (lambda (x) (emit-body! x #f)) (frame-reader-read! reader bytes))
           (unless (null? stray)
             (emit (stray-lines stray))
             (set! stray '())))
         void))]
    ;; A first piece that starts past from is output the log no longer
    ;; held, so it may begin inside a line.
    [(lines)
     (let ([reader #f] [base 0] [stray '()])
       (read-pieces!
         (lambda (bytes end)
           (unless reader
             (set! base (- end (bytevector-length bytes)))
             (set! reader
               (if (> base from)
                   (make-mid-stream-line-reader (lambda (skipped) (when log? (set! stray (cons skipped stray)))))
                   (make-line-reader))))
           (let ([lines (line-reader-read! reader bytes)])
             (unless (null? stray)
               (emit (stray-lines stray))
               (set! stray '()))
             (for-each (lambda (line) (emit-body! (car line) (+ base (cdr line)))) lines)))
         (lambda ()
           (when reader
             (let ([cut (line-reader-held reader)])
               (when (and log? (fx> (bytevector-length cut) 0))
                 (emit (vector 'cut #f (log-line "cut: " (utf8->string cut))))))))))]))

(module %internals
  (make-handlers handlers? handlers-request handlers-notification handlers-cancel handlers-orphan handlers-exit
   no-handlers make-already-answered
   make-follow follow-owner follow-handlers follow-job follow-job-set! follow-end-sent? follow-end-sent?-set!
   follow-job-ended? follow-job-ended?-set! follow-inbox follow-inbox-set! follow-held? follow-held?-set!
   make-connection is-connection? %connection-name %connection-framing %connection-user?
   %connection-process %connection-process-set! %connection-follow %connection-follow-set!
   %connection-running? %connection-running?-set! %connection-status %connection-status-set!
   %connection-pending %connection-next-id next-id! %connection-finished? %connection-finished?-set!
   %connection-events %connection-events-set!
   %connection-frame-error-reported? %connection-frame-error-reported?-set!
   %connection-output-end %connection-output-end-set! %connection-logged-end %connection-logged-end-set!
   %connection-handlers %connection-owner following?
   make-pending is-pending? %pending-connection %pending-id %pending-method %pending-waiting?
   pending-done! %pending-resume %pending-resume-set! %pending-timer-set!
   %pending-on-result %pending-on-error %pending-owner
   make-events-log adopt-events-log %events-log-buffer
   connections remember-connection! forget-connection! append-to-log! watch-owner!)

  (define-record-type (%handlers make-handlers handlers?)
    (sealed #t)
    (fields (immutable request handlers-request) (immutable notification handlers-notification)
            (immutable cancel handlers-cancel) (immutable orphan handlers-orphan) (immutable exit handlers-exit)))

  (define no-handlers (make-handlers #f #f #f #f #f))

  (define-record-type (%already-answered make-already-answered already-answered?)
    (sealed #t))

  ;; Messages wait in the inbox, oldest first, while a task that handling
  ;; a message handed work to has yet to take its turn, so the task sees
  ;; that message's effect before any message the program wrote after it.
  (define-record-type (%follow make-follow follow?)
    (sealed #t)
    (fields (immutable owner follow-owner) (immutable handlers follow-handlers)
            (mutable job follow-job follow-job-set!)
            (mutable end-sent? follow-end-sent? follow-end-sent?-set!)
            (mutable job-ended? follow-job-ended? follow-job-ended?-set!)
            (mutable inbox follow-inbox follow-inbox-set!)
            (mutable held? follow-held? follow-held?-set!))
    (protocol
      (lambda (new)
        (lambda (owner handlers)
          (new owner handlers #f #f #f '() #f)))))

  (define-record-type (%connection make-connection is-connection?)
    (sealed #t)
    (fields name framing user? pending
            (mutable process) (mutable follow) (mutable running?) (mutable status)
            (mutable next-id) (mutable finished?) (mutable events) (mutable frame-error-reported?)
            (mutable output-end) (mutable logged-end))
    (protocol
      (lambda (new)
        (lambda (name framing user? next-id output-end logged-end)
          (new name framing user? (make-eqv-hashtable) #f #f #t #f next-id #f #f #f output-end logged-end)))))

  (define (%connection-handlers c)
    (let ([f (%connection-follow c)])
      (if f (follow-handlers f) no-handlers)))

  (define (%connection-owner c)
    (let ([f (%connection-follow c)])
      (and f (follow-owner f))))

  ;; The procedures this plugin hands to processes and jobs call this
  ;; first, since they may be called once this plugin has unloaded, when
  ;; its other definitions raise.
  (define (following? c f)
    (and (eq? f (%connection-follow c)) (not (%connection-finished? c))))

  (define (next-id! c)
    (let ([id (fx+ (%connection-next-id c) 1)])
      (%connection-next-id-set! c id)
      id))

  (define-record-type (%pending make-pending is-pending?)
    (sealed #t)
    (fields connection id method owner on-result on-error
            (mutable waiting?) (mutable resume) (mutable timer))
    (protocol
      (lambda (new)
        (lambda (connection id method owner on-result on-error)
          (new connection id method owner on-result on-error #t #f #f)))))

  (define (pending-done! p)
    (%pending-waiting?-set! p #f)
    (hashtable-delete! (%connection-pending (%pending-connection p)) (%pending-id p))
    (when (%pending-timer p)
      (timers:cancel! (%pending-timer p))
      (%pending-timer-set! p #f)))

  (define connections '())

  (define (remember-connection! c) (set! connections (cons c connections)))

  (define (forget-connection! c) (set! connections (remq c connections)))

  ;; The unload of the module that started a connection stops its process
  ;; and job without calling their procedures, so the connection is dropped
  ;; then, or it would read as running and requests other modules wait for
  ;; would never end. One unload action per owner drops all its
  ;; connections, so many connections make one change, not many.
  (define watched-owners (make-eq-hashtable))

  (define (watch-owner! owner)
    (unless (hashtable-contains? watched-owners owner)
      (hashtable-set! watched-owners owner #t)
      (on-unload
        (lambda ()
          (hashtable-delete! watched-owners owner)
          (for-each
            (lambda (c)
              (when (eq? (%connection-owner c) owner)
                (if (%connection-user? c)
                    (%unfollow! c (%ended-by "the following module unloaded"))
                    (%drop! c))))
            connections)))))

  ;; The log's lines are counted in a queue of their lengths, so trimming
  ;; never reads the buffer's text.
  (define-record-type (%events-log make-events-log events-log?)
    (sealed #t)
    (fields buffer (mutable total) (mutable head) (mutable tail))
    (protocol (lambda (new) (lambda (buffer) (new buffer 0 '() '())))))

  (define (add-line-length! log n)
    (let ([cell (list n)])
      (if (null? (%events-log-head log))
          (%events-log-head-set! log cell)
          (set-cdr! (%events-log-tail log) cell))
      (%events-log-tail-set! log cell)
      (%events-log-total-set! log (+ (%events-log-total log) n))))

  (define (append-to-log! c line)
    (let* ([buffer (events-buffer c)] [log (%connection-events c)]
           [doc (buffers:document buffer)] [end (fx- (document:length doc) 1)])
      (buffers:splice! buffer end end (document:from-datum (string-append line "\n")))
      (add-line-length! log (fx+ (string-length line) 1))
      (trim-log! log)))

  (define (adopt-events-log buffer)
    (let ([log (make-events-log buffer)] [text (document:text (buffers:document buffer))])
      (let loop ([start 0] [i 0])
        (cond
          [(fx= i (string-length text)) log]
          [(char=? (string-ref text i) #\newline)
           (add-line-length! log (fx+ (fx- i start) 1))
           (loop (fx+ i 1) (fx+ i 1))]
          [else (loop start (fx+ i 1))]))))

  (define (trim-log! log)
    (let ([size (events-log-size)])
      (let loop ([drop 0])
        (if (and (> (%events-log-total log) size) (pair? (%events-log-head log)))
            (let ([n (car (%events-log-head log))])
              (%events-log-head-set! log (cdr (%events-log-head log)))
              (%events-log-total-set! log (- (%events-log-total log) n))
              (loop (+ drop n)))
            (when (> drop 0)
              (buffers:splice! (%events-log-buffer log) 1 (+ 1 drop) (document:from-datum "")))))))

  (record-writer (record-type-descriptor %already-answered)
    (lambda (v port write) (display "#<jsonrpc:already-answered>" port)))

  (record-writer (record-type-descriptor %connection)
    (lambda (c port write) (fprintf port "#<jsonrpc-connection ~a>" (%connection-name c))))

  (record-writer (record-type-descriptor %pending)
    (lambda (p port write)
      (fprintf port "#<jsonrpc-pending ~a ~a>" (%connection-name (%pending-connection p)) (%pending-method p)))))

(import %internals)

;; The line is an expression so that, with the log off, a message is not
;; decoded only to be dropped. A line the job did not make is #f.
(define-syntax %log!
  (syntax-rules ()
    [(_ c line) (when (> (events-log-size) 0) (let ([l line]) (when l (append-to-log! c l))))]))

(define-syntax handlers
  (lambda (x)
    (define names '(request notification cancel orphan exit))
    (define (check-names given)
      (let loop ([given given] [seen '()])
        (unless (null? given)
          (let ([name (syntax->datum (car given))])
            (unless (memq name names)
              (syntax-violation 'jsonrpc:handlers "unknown clause" x (car given)))
            (when (memq name seen)
              (syntax-violation 'jsonrpc:handlers "clause given twice" x (car given)))
            (loop (cdr given) (cons name seen))))))
    (syntax-case x ()
      [(_ [name value] ...)
       (for-all identifier? #'(name ...))
       (begin
         (check-names #'(name ...))
         (with-syntax ([(temporary ...) (generate-temporaries #'(name ...))])
           (with-syntax ([(argument ...)
                          (let ([given (map cons (syntax->datum #'(name ...)) #'(temporary ...))])
                            (map (lambda (name) (cond [(assq name given) => cdr] [else #'#f])) names))])
             #'(let* ([temporary value] ...) (%make-checked-handlers argument ...)))))]
      [_ (syntax-violation 'jsonrpc:handlers "expected (jsonrpc:handlers [name procedure] ...)" x)])))

(define (%make-checked-handlers on-request on-notification on-cancel on-orphan on-exit)
  (for-each
    (lambda (p)
      (unless (or (not p) (procedure? p))
        (assertion-violation 'jsonrpc:handlers "not a procedure" p)))
    (list on-request on-notification on-cancel on-orphan on-exit))
  (make-handlers on-request on-notification on-cancel on-orphan on-exit))

(define already-answered (make-already-answered))

(define (%check-connection who c)
  (unless (is-connection? c)
    (assertion-violation who "not a jsonrpc connection" c)))

(define (%check-method who method)
  (unless (string? method)
    (assertion-violation who "not a string" method)))

(define (%params? v)
  (or (eq? v 'null) (vector? v) (and (list? v) (for-all pair? v))))

(define (%check-params who params)
  (unless (%params? params)
    (assertion-violation who "not a JSON object, array or null" params)))

(define (%ended c)
  (condition (%make-ended (%connection-status c)) (make-who-condition 'jsonrpc)
    (make-message-condition (format "~a ended" (%connection-name c)))))

(define (%ended-by message)
  (condition (%make-ended #f) (make-who-condition 'jsonrpc) (make-message-condition message)))

(define (%reporting thunk)
  (guard (e [(not (cancelled? e)) (report e)])
    (thunk)))

(define (%send! c message)
  (let ([bytes (json-rpc-message->bytevector message)])
    (%log! c (log-line "--> " (utf8->string bytes)))
    (processes:send! (%connection-process c)
      (if (eq? (%connection-framing c) (framing lines)) (body->line bytes) (body->frame bytes)))))

(define (%call-cancel! c id)
  (let ([cancel (handlers-cancel (%connection-handlers c))])
    (when cancel
      (%reporting (lambda () (call-as-owner (%connection-owner c) (lambda () (cancel c id))))))))

(define (%check-start who name command handlers options)
  (unless (string? name)
    (assertion-violation who "not a string" name))
  (unless (and (list? command) (pair? command) (for-all string? command))
    (assertion-violation who "not a list of a program and its arguments" command))
  (unless (handlers? handlers)
    (assertion-violation who "not jsonrpc:handlers" handlers))
  (unless (processes:options? options)
    (assertion-violation who "not processes:options" options))
  (when (processes:options-terminal options)
    (assertion-violation who "a connection has no terminal" options))
  (when (processes:options-separate-stderr options)
    (assertion-violation who "a connection keeps standard error apart itself" options)))

(define (%offset? v) (and (integer? v) (exact? v) (>= v 0)))

(define (%saved-connection? v)
  (and (vector? v) (fx= (vector-length v) 6)
       (string? (vector-ref v 0)) (string? (vector-ref v 1))
       (%offset? (vector-ref v 2)) (%offset? (vector-ref v 3)) (%offset? (vector-ref v 4))
       (or (not (vector-ref v 5)) (string? (vector-ref v 5)))))

(saved:define-saved %user-connections '() (lambda (v) (and (list? v) (for-all %saved-connection? v))))

(define (%save-user-connections!)
  (saved:set! %user-connections
    (map (lambda (c)
           (let* ([log (%connection-events c)] [buffer (and log (%events-log-buffer log))])
             (vector (%connection-name c) (processes:id (%connection-process c)) (%connection-next-id c)
                     (%connection-output-end c) (%connection-logged-end c)
                     (and buffer (buffers:live? buffer) (buffers:name buffer)))))
         (filter %connection-user? connections))))

;; A user process ends with Tuna, so after a restart no entry's process is
;; found.
(define (%revive! entry)
  (let ([process (processes:find (vector-ref entry 1))])
    (when process
      (let ([c (make-connection (vector-ref entry 0) (framing lines) #t (vector-ref entry 2) (vector-ref entry 3)
                 (vector-ref entry 4))]
            [buffer (and (vector-ref entry 5) (buffers:find (vector-ref entry 5)))])
        (%connection-process-set! c process)
        (when buffer (%connection-events-set! c (adopt-events-log buffer)))
        (remember-connection! c)))))

(define (%start-reading! c f from)
  (follow-job-set! f
    (jobs:start %reader (vector (%connection-framing c) (> (events-log-size) 0) from)
      (lambda (value) (when (following? c f) (%take! c f value)))
      (lambda (ended) (when (following? c f) (%job-ended! c f))))))

(define (%output-receiver c f)
  (lambda (bytes end)
    (when (following? c f)
      (if (eof-object? bytes)
          (%end-reading! f)
          (jobs:send! (follow-job f) (cons bytes end))))))

(define (%exit-receiver c f)
  (lambda (status) (when (following? c f) (%exited! c f status))))

(define start
  (case-lambda
    [(name command handlers) (start name command handlers (processes:options) (framing content-length))]
    [(name command handlers options) (start name command handlers options (framing content-length))]
    [(name command handlers options message-framing)
     (%check-start 'jsonrpc:start name command handlers options)
     (unless (and (symbol? message-framing) (enum-set-member? message-framing (enum-set-universe (%framings))))
       (assertion-violation 'jsonrpc:start "not a jsonrpc:framing" message-framing))
     (let* ([c (make-connection name message-framing #f 0 0 0)]
            [f (make-follow (current-owner) handlers)]
            [stderr (processes:line-receiver 0
                      (lambda (line end)
                        (unless (or (eof-object? line) (%connection-finished? c)) (%log! c (log-line "stderr: " line)))))])
       (%connection-follow-set! c f)
       (%start-reading! c f 0)
       (remember-connection! c)
       (%connection-process-set! c
         (guard (e [#t (jobs:stop! (follow-job f)) (forget-connection! c) (raise e)])
           (processes:start (car command) (cdr command) (%output-receiver c f) (%exit-receiver c f)
             (processes:options
               [directory (processes:options-directory options)]
               [environment (processes:options-environment options)])
             stderr)))
       (watch-owner! (current-owner))
       c)]))

(define start-for-user
  (case-lambda
    [(name command handlers) (start-for-user name command handlers (processes:options))]
    [(name command handlers options)
     (%check-start 'jsonrpc:start-for-user name command handlers options)
     (let ([c (make-connection name (framing lines) #t 0 0 0)])
       (%connection-process-set! c
         (processes:start-for-user (car command) (cdr command)
           (processes:options
             [directory (processes:options-directory options)]
             [environment (processes:options-environment options)]
             [separate-stderr #t]
             [full-log (processes:full-log pause)])))
       (remember-connection! c)
       (%follow! c 0 handlers)
       (%save-user-connections!)
       c)]))

(define (%follow! c from handlers)
  (let ([old (%connection-follow c)] [f (make-follow (current-owner) handlers)])
    (%connection-follow-set! c f)
    (when old (jobs:stop! (follow-job old)))
    (%start-reading! c f from)
    (let ([start (processes:attach! (%connection-process c) from (%output-receiver c f) (%exit-receiver c f))])
      (%connection-output-end-set! c start)
      (watch-owner! (current-owner))
      start)))

;; A task still waiting raises instead of waiting for an answer that now
;; goes to the next follower.
(define (%unfollow! c ended)
  (let ([f (%connection-follow c)])
    (when f
      (%connection-follow-set! c #f)
      (jobs:stop! (follow-job f))))
  (let-values ([(ids waiting) (hashtable-entries (%connection-pending c))])
    (vector-for-each
      (lambda (p)
        (pending-done! p)
        (when (%pending-resume p)
          ((%pending-resume p) (lambda () (raise ended)))))
      waiting)))

(define (%events-log-size-changed size)
  (for-each
    (lambda (c)
      (let ([f (%connection-follow c)])
        (unless (or (not f) (follow-end-sent? f) (follow-job-ended? f) (%connection-finished? c))
          (jobs:send! (follow-job f) (if (> size 0) 'log-on 'log-off)))))
    connections))

(define (%take! c f value)
  (follow-inbox-set! f (append (follow-inbox f) (list value)))
  (%drain! c f))

(define (%drain! c f)
  (let loop ()
    (when (and (pair? (follow-inbox f)) (not (follow-held? f)) (following? c f))
      (let ([value (car (follow-inbox f))])
        (follow-inbox-set! f (cdr (follow-inbox f)))
        (%parsed! c value)
        (loop))))
  (when (following? c f) (%finish-if-done! c f)))

;; The main loop runs tasks first in, first out, so the task spawned here
;; runs after the task just woken or spawned.
(define (%hold-for-task! c)
  (let ([f (%connection-follow c)])
    (when (and f (following? c f) (not (follow-held? f)))
      (follow-held?-set! f #t)
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (call-with-cancellation-masked
                (lambda (restore)
                  (follow-held?-set! f #f)
                  (%drain! c f))))))))))

(define (%end-reading! f)
  (unless (follow-end-sent? f)
    (follow-end-sent?-set! f #t)
    (jobs:send! (follow-job f) 'end)))

(define (%exited! c f status)
  (%connection-running?-set! c #f)
  (%connection-status-set! c status)
  (%end-reading! f)
  (%finish-if-done! c f))

(define (%job-ended! c f)
  (follow-job-ended?-set! f #t)
  (%finish-if-done! c f))

;; Answers still in the job when the program exits are delivered before
;; the waiting requests fail, so an exit after its last answer loses none.
;; A user process's standard error is kept, not followed, so it is logged
;; once the program has ended.
(define (%finish-if-done! c f)
  (when (and (not (%connection-running? c)) (follow-job-ended? f) (null? (follow-inbox f)) (not (follow-held? f))
             (not (%connection-finished? c)))
    (%connection-finished?-set! c #t)
    (forget-connection! c)
    (when (%connection-user? c)
      (let ([errors (processes:error-output (%connection-process c))])
        (when errors
          (for-each (lambda (line) (%log! c line)) (log-lines "stderr: " (utf8->string errors))))))
    (let-values ([(ids waiting) (hashtable-entries (%connection-pending c))])
      (vector-for-each (lambda (p) (%fail! p (%ended c))) waiting))
    (when (%connection-user? c) (%save-user-connections!))
    (let ([on-exit (handlers-exit (follow-handlers f))])
      (when on-exit
        (%reporting (lambda () (call-as-owner (follow-owner f) (lambda () (on-exit c (%connection-status c))))))))))

(define (%answer! p value)
  (pending-done! p)
  (if (%pending-resume p)
      ((%pending-resume p) (lambda () value))
      (%run-for p (%pending-on-result p) value))
  (%hold-for-task! (%pending-connection p)))

(define (%fail! p condition)
  (pending-done! p)
  (if (%pending-resume p)
      ((%pending-resume p) (lambda () (raise condition)))
      (%run-for p (%pending-on-error p) condition))
  (%hold-for-task! (%pending-connection p)))

;; The procedures of an async request run for the owner that sent it; one
;; that has been unloaded since gets nothing.
(define (%run-for p procedure value)
  (let ([owner (%pending-owner p)])
    (when (owner-live? owner)
      (call-as-owner owner (lambda () (spawn-task (lambda (restore) (procedure value))))))))

(define (%parsed! c value)
  (let* ([end (vector-ref value 1)]
         [again? (and end (<= end (%connection-logged-end c)))])
    (when end
      (%connection-output-end-set! c end)
      (unless again? (%connection-logged-end-set! c end)))
    (case (vector-ref value 0)
      [(body)
       (unless again? (%log! c (vector-ref value 2)))
       (let ([message (guard (e [(json-rpc-error? e)
                                 (unless again? (%log! c (log-line "not a JSON-RPC message: " (condition-message e))))
                                 #f])
                        (json->json-rpc-message (vector-ref value 3)))])
         (when message (%received! c message again?)))]
      [(not-json)
       (unless again?
         (%log! c (vector-ref value 2))
         (%log! c (log-line "not JSON: " (vector-ref value 3))))]
      [(stray) (for-each (lambda (line) (%log! c line)) (vector-ref value 2))]
      [(cut) (%log! c (vector-ref value 2))]
      [(frame-error) (unless again? (%frame-error! c (vector-ref value 2)))])))

;; Only the first is reported, so a program that keeps writing stray
;; headers does not fill the echo area.
(define (%frame-error! c message)
  (%log! c (log-line "frame error: " message))
  (unless (%connection-frame-error-reported? c)
    (%connection-frame-error-reported?-set! c #t)
    (report (condition (make-warning) (make-who-condition 'jsonrpc)
              (make-message-condition (format "~a broke the framing: ~a; its events log has the rest"
                                        (%connection-name c) message))))))

(define (%received! c message again?)
  (cond
    [(json-rpc-response? message)
     (let ([p (hashtable-ref (%connection-pending c) (json-rpc-response-id message) #f)])
       (cond
         [(not p)
          (unless again? (%log! c (format "no request waits for: ~s" (json-rpc-response-id message))))
          (let ([orphan (handlers-orphan (%connection-handlers c))])
            (when orphan
              (%reporting (lambda () (call-as-owner (%connection-owner c) (lambda () (orphan c message)))))))]
         [(json-rpc-response-error message) => (lambda (e) (%fail! p e))]
         [else (%answer! p (json-rpc-response-result message))]))]
    [(json-rpc-notification? message)
     (let ([notification (handlers-notification (%connection-handlers c))])
       (when notification
         (%reporting
           (lambda ()
             (call-as-owner (%connection-owner c)
               (lambda ()
                 (notification c (json-rpc-notification-method message) (json-rpc-notification-params message))))))))]
    [(json-rpc-request? message)
     (let ([handlers (%connection-handlers c)])
       (call-as-owner (%connection-owner c) (lambda () (spawn-task (lambda (restore) (%answer-request! c handlers message)))))
       (%hold-for-task! c))]))

(define (%answer-request! c handlers message)
  (let ([id (json-rpc-request-id message)] [method (json-rpc-request-method message)]
        [answer (handlers-request handlers)])
    (define (send-error! e) (when (%connection-running? c) (%send! c (make-json-rpc-error-response id e))))
    (cond
      [(not answer)
       (send-error! (make-json-rpc-error json-rpc-method-not-found-code (string-append "method not found: " method)))]
      [else
       (let ([result (guard (e [(json-rpc-error? e) (send-error! e) #f]
                               [(cancelled? e) (raise e)]
                               [else
                                (report e)
                                (send-error! (make-json-rpc-error json-rpc-internal-error-code (%message-of e)))
                                #f])
                       (list (answer c method (json-rpc-request-params message))))])
         (when (and result (not (eq? (car result) already-answered)) (%connection-running? c))
           (%send! c (make-json-rpc-response id (car result)))))])))

(define (%message-of e)
  (cond
    [(not (message-condition? e)) "internal error"]
    [(and (format-condition? e) (irritants-condition? e))
     (apply format (condition-message e) (condition-irritants e))]
    [else (condition-message e)]))

(define (%new-pending! who c method params owner on-result on-error)
  (%check-connection who c)
  (%check-method who method)
  (%check-params who params)
  (let* ([id (next-id! c)] [p (make-pending c id method owner on-result on-error)])
    (hashtable-set! (%connection-pending c) id p)
    (values p (make-json-rpc-request id method params))))

(define request
  (case-lambda
    [(c method params) (request c method params (request-timeout))]
    [(c method params timeout)
     (unless (or (not timeout) (and (real? timeout) (>= timeout 0)))
       (assertion-violation 'jsonrpc:request "not a number of seconds or #f" timeout))
     (let-values ([(p message) (%new-pending! 'jsonrpc:request c method params #f #f #f)])
       (unless (%connection-running? c)
         (pending-done! p)
         (raise (%ended c)))
       (with-exception-handler
         (lambda (e)
           (when (%pending-waiting? p)
             (pending-done! p)
             (%call-cancel! c (%pending-id p)))
           (raise-continuable e))
         (lambda ()
           (suspend
             (lambda (resume)
               (%pending-resume-set! p resume)
               (%send! c message)
               (when timeout
                 (%pending-timer-set! p
                   (timers:run-after timeout
                     (lambda ()
                       (when (%pending-waiting? p)
                         (%fail! p (condition (%make-timeout method) (make-who-condition 'jsonrpc:request)
                                     (make-message-condition
                                       (format "~a gave no answer to ~a in ~a s" (%connection-name c) method timeout))))))))))))))]))

(define (request-async c method params on-result on-error)
  (unless (procedure? on-result)
    (assertion-violation 'jsonrpc:request-async "not a procedure" on-result))
  (unless (procedure? on-error)
    (assertion-violation 'jsonrpc:request-async "not a procedure" on-error))
  (let-values ([(p message) (%new-pending! 'jsonrpc:request-async c method params (current-owner) on-result on-error)])
    (if (%connection-running? c)
        (%send! c message)
        (%fail! p (%ended c)))
    p))

(define (cancel! p)
  (unless (is-pending? p)
    (assertion-violation 'jsonrpc:cancel! "not a pending request" p))
  (when (%pending-waiting? p)
    (pending-done! p)
    (%call-cancel! (%pending-connection p) (%pending-id p))))

(define (notify c method params)
  (%check-connection 'jsonrpc:notify c)
  (%check-method 'jsonrpc:notify method)
  (%check-params 'jsonrpc:notify params)
  (when (%connection-running? c)
    (%send! c (make-json-rpc-notification method params))))

(define (stop! c)
  (%check-connection 'jsonrpc:stop! c)
  (processes:stop! (%connection-process c)))

(define (running? c)
  (%check-connection 'jsonrpc:running? c)
  (%connection-running? c))

(define (connection-name c)
  (%check-connection 'jsonrpc:connection-name c)
  (%connection-name c))

(define (connection-process c)
  (%check-connection 'jsonrpc:connection-process c)
  (%connection-process c))

(define (connection? v) (is-connection? v))

(define (user-connection? v) (and (is-connection? v) (%connection-user? v)))

(define (connection-id c)
  (unless (user-connection? c)
    (assertion-violation 'jsonrpc:connection-id "not a user connection" c))
  (processes:id (%connection-process c)))

(define (output-end c)
  (unless (user-connection? c)
    (assertion-violation 'jsonrpc:output-end "not a user connection" c))
  (%connection-output-end c))

(define (follow! c from handlers)
  (unless (user-connection? c)
    (assertion-violation 'jsonrpc:follow! "not a user connection" c))
  (unless (%offset? from)
    (assertion-violation 'jsonrpc:follow! "not an output offset" from))
  (unless (handlers? handlers)
    (assertion-violation 'jsonrpc:follow! "not jsonrpc:handlers" handlers))
  (when (%connection-finished? c)
    (assertion-violation 'jsonrpc:follow! "followed to its end" c))
  (let ([follower (%connection-owner c)])
    (when (and follower (not (eq? follower (current-owner))))
      (assertion-violation 'jsonrpc:follow! "already followed by" (owner-name follower))))
  (when (> from (processes:output-end (%connection-process c)))
    (assertion-violation 'jsonrpc:follow! "past the output's end" from))
  (%follow! c from handlers))

(define (find id)
  (unless (string? id)
    (assertion-violation 'jsonrpc:find "not a string" id))
  (exists (lambda (c) (and (%connection-user? c) (string=? id (processes:id (%connection-process c))) c))
          connections))

(define (pending? v) (is-pending? v))

(define (events-buffer c)
  (%check-connection 'jsonrpc:events-buffer c)
  (let ([log (%connection-events c)])
    (if (and log (buffers:live? (%events-log-buffer log)))
        (%events-log-buffer log)
        (let ([b (buffers:make (buffers:free-name (string-append "*" (%connection-name c) " events*")) (%events '()))])
          (buffers:set-silent! b #t)
          (modes:set-major-mode events-mode b)
          (%connection-events-set! c (make-events-log b))
          b))))

(define (%drop! c)
  (unless (%connection-finished? c)
    (%connection-finished?-set! c #t)
    (%connection-running?-set! c #f)
    (forget-connection! c)
    (let-values ([(ids waiting) (hashtable-entries (%connection-pending c))])
      (vector-for-each (lambda (p) (%fail! p (%ended c))) waiting))))

;; A connection's process, job and waiting tasks may belong to a module
;; that stays loaded, so the requests fail now and the process's and job's
;; procedures, which call this plugin's, are told it is gone before they
;; are stopped.
(on-unload
  (lambda ()
    (%save-user-connections!)
    (for-each
      (lambda (c)
        (cond
          [(%connection-user? c) (%unfollow! c (%ended-by "jsonrpc unloaded"))]
          [else
           (let ([f (%connection-follow c)])
             (%drop! c)
             (processes:stop! (%connection-process c))
             (jobs:stop! (follow-job f)))]))
      connections)))

(hooks:add! events-mode-hook %no-revert)

(for-each %revive! (%user-connections))

(%save-user-connections!)

#!tuna
(import (processes) (jobs) (buffers) (document) (modes) (json-rpc framing) (json-rpc) (jsonrpc log-lines) (hooks) (options) (tables) (timers))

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
  (define log? (cdr settings))
  (define (message-of c)
    (cond
      [(not (message-condition? c)) "not JSON"]
      [(and (format-condition? c) (irritants-condition? c))
       (apply format (condition-message c) (condition-irritants c))]
      [else (condition-message c)]))
  (define (emit-body! x)
    (emit
      (cond
        [(frame-error? x) (vector 'frame-error (condition-message x))]
        [else
         (let ([line (and log? (log-line "<-- " (utf8->string x)))])
           (guard (c [(json-error? c) (vector 'not-json line (message-of c))])
             (vector 'body line (bytevector->json x))))])))
  (define (read-pieces! read-piece! at-end!)
    (let loop ()
      (let ([piece (receive)])
        (case piece
          [(end) (at-end!)]
          [(log-on log-off) (set! log? (eq? piece 'log-on)) (loop)]
          [else (read-piece! piece) (loop)]))))
  (case (car settings)
    [(content-length)
     (let* ([stray '()]
            [reader (make-frame-reader (lambda (bytes) (when log? (set! stray (cons bytes stray)))))])
       (read-pieces!
         (lambda (piece)
           (for-each emit-body! (frame-reader-read! reader piece))
           (unless (null? stray)
             (emit (vector 'stray (log-lines "stray: " (apply string-append (map utf8->string (reverse stray))))))
             (set! stray '())))
         void))]
    [(lines)
     (let ([reader (make-line-reader)])
       (read-pieces!
         (lambda (piece) (for-each (lambda (line) (emit-body! (car line))) (line-reader-read! reader piece)))
         (lambda ()
           (let ([cut (line-reader-held reader)])
             (when (and log? (fx> (bytevector-length cut) 0))
               (emit (vector 'cut (log-line "cut: " (utf8->string cut)))))))))]))

(module %internals
  (make-handlers handlers? handlers-request handlers-notification handlers-cancel handlers-exit
   make-connection is-connection? %connection-name %connection-framing %connection-process %connection-process-set!
   %connection-send %connection-send-set! %connection-close %connection-close-set!
   %connection-job %connection-job-set! %connection-handlers %connection-owner
   %connection-running? %connection-running?-set! %connection-status %connection-status-set!
   %connection-pending next-id! %connection-end-sent? %connection-end-sent?-set!
   %connection-job-ended? %connection-job-ended?-set! %connection-finished? %connection-finished?-set!
   %connection-events %connection-answering
   %connection-frame-error-reported? %connection-frame-error-reported?-set!
   %connection-inbox %connection-inbox-set! %connection-held? %connection-held?-set!
   make-pending is-pending? %pending-connection %pending-id %pending-method %pending-waiting?
   pending-done! %pending-resume %pending-resume-set! %pending-timer-set!
   %pending-on-result %pending-on-error %pending-owner
   new-events-log is-events-log? log-buffer
   connections remember-connection! forget-connection! append-to-log!)

  (define-record-type (%handlers make-handlers handlers?)
    (sealed #t)
    (fields (immutable request handlers-request) (immutable notification handlers-notification)
            (immutable cancel handlers-cancel) (immutable exit handlers-exit)))

  ;; Messages wait in the inbox, oldest first, while a task that handling
  ;; a message handed work to has yet to take its turn, so the task sees
  ;; that message's effect before any message the program wrote after it.
  (define-record-type (%connection make-connection is-connection?)
    (sealed #t)
    (fields name framing handlers owner pending events answering
            (mutable process) (mutable send) (mutable close) (mutable job) (mutable running?) (mutable status)
            (mutable next-id) (mutable end-sent?) (mutable job-ended?) (mutable finished?)
            (mutable frame-error-reported?) (mutable inbox) (mutable held?))
    (protocol
      (lambda (new)
        (lambda (name framing handlers owner events)
          (new name framing handlers owner (make-eqv-hashtable) events (make-hashtable equal-hash equal?)
               #f #f #f #f #t #f 0 #f #f #f #f '() #f)))))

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

  ;; The log's lines are counted in a queue of their lengths, so trimming
  ;; never reads the buffer's text.
  (define-record-type (%events-log new-events-log is-events-log?)
    (sealed #t)
    (fields name shared? (mutable buffer) (mutable total) (mutable head) (mutable tail))
    (protocol (lambda (new) (lambda (name shared?) (new name shared? #f 0 '() '())))))

  (define (log-buffer log)
    (let ([b (%events-log-buffer log)])
      (if (and b (buffers:live? b))
          b
          (let ([b (buffers:make (buffers:free-name (string-append "*" (%events-log-name log) " events*")) (%events '()))])
            (buffers:set-silent! b #t)
            (modes:set-major-mode events-mode b)
            (%events-log-buffer-set! log b)
            (%events-log-total-set! log 0)
            (%events-log-head-set! log '())
            (%events-log-tail-set! log '())
            b))))

  (define (append-to-log! c line)
    (let* ([log (%connection-events c)] [buffer (log-buffer log)]
           [line (if (%events-log-shared? log) (string-append (%connection-name c) " " line) line)]
           [doc (buffers:document buffer)] [end (fx- (document:length doc) 1)]
           [n (fx+ (string-length line) 1)] [cell (list n)])
      (buffers:splice! buffer end end (document:from-datum (string-append line "\n")))
      (if (null? (%events-log-head log))
          (%events-log-head-set! log cell)
          (set-cdr! (%events-log-tail log) cell))
      (%events-log-tail-set! log cell)
      (%events-log-total-set! log (+ (%events-log-total log) n))
      (trim-log! log)))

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
    (define names '(request notification cancel exit))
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

(define (%make-checked-handlers on-request on-notification on-cancel on-exit)
  (for-each
    (lambda (p)
      (unless (or (not p) (procedure? p))
        (assertion-violation 'jsonrpc:handlers "not a procedure" p)))
    (list on-request on-notification on-cancel on-exit))
  (make-handlers on-request on-notification on-cancel on-exit))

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

(define (%reporting thunk)
  (guard (e [(not (cancelled? e)) (report e)])
    (thunk)))

(define (%send! c message)
  (let ([bytes (json-rpc-message->bytevector message)])
    (%log! c (log-line "--> " (utf8->string bytes)))
    ((%connection-send c) (if (eq? (%connection-framing c) (framing lines)) (body->line bytes) (body->frame bytes)))))

(define (%call-cancel! c id)
  (let ([cancel (handlers-cancel (%connection-handlers c))])
    (when cancel
      (%reporting (lambda () (call-as-owner (%connection-owner c) (lambda () (cancel c id))))))))

(define (%check-framing who framing)
  (unless (and (symbol? framing) (enum-set-member? framing (enum-set-universe (%framings))))
    (assertion-violation who "not a jsonrpc:framing" framing)))

(define (%new-connection! name framing handlers events)
  (let ([c (make-connection name framing handlers (current-owner) (or events (new-events-log name #f)))])
    (%connection-job-set! c
      (jobs:start %reader (cons framing (> (events-log-size) 0))
        (lambda (value) (unless (%connection-finished? c) (%take! c value)))
        (lambda (ended) (unless (%connection-finished? c) (%job-ended! c)))))
    (remember-connection! c)
    c))

(define open
  (case-lambda
    [(name send close handlers) (open name send close handlers (framing content-length) #f)]
    [(name send close handlers framing) (open name send close handlers framing #f)]
    [(name send close handlers framing events)
     (unless (string? name)
       (assertion-violation 'jsonrpc:open "not a string" name))
     (unless (procedure? send)
       (assertion-violation 'jsonrpc:open "not a procedure" send))
     (unless (procedure? close)
       (assertion-violation 'jsonrpc:open "not a procedure" close))
     (unless (handlers? handlers)
       (assertion-violation 'jsonrpc:open "not jsonrpc:handlers" handlers))
     (%check-framing 'jsonrpc:open framing)
     (unless (or (not events) (is-events-log? events))
       (assertion-violation 'jsonrpc:open "neither a jsonrpc events log nor #f" events))
     (let ([c (%new-connection! name framing handlers events)])
       (%connection-send-set! c send)
       (%connection-close-set! c close)
       c)]))

(define (receive! c bytes)
  (%check-connection 'jsonrpc:receive! c)
  (unless (bytevector? bytes)
    (assertion-violation 'jsonrpc:receive! "not a bytevector" bytes))
  (unless (or (%connection-end-sent? c) (%connection-finished? c))
    (jobs:send! (%connection-job c) bytes)))

(define (ended! c status)
  (%check-connection 'jsonrpc:ended! c)
  (when (and (%connection-running? c) (not (%connection-finished? c)))
    (%exited! c status)))

(define start
  (case-lambda
    [(name command handlers) (start name command handlers (processes:options) (framing content-length))]
    [(name command handlers options) (start name command handlers options (framing content-length))]
    [(name command handlers options framing)
     (unless (string? name)
       (assertion-violation 'jsonrpc:start "not a string" name))
     (unless (and (list? command) (pair? command) (for-all string? command))
       (assertion-violation 'jsonrpc:start "not a list of a program and its arguments" command))
     (unless (handlers? handlers)
       (assertion-violation 'jsonrpc:start "not jsonrpc:handlers" handlers))
     (unless (processes:options? options)
       (assertion-violation 'jsonrpc:start "not processes:options" options))
     (when (processes:options-terminal options)
       (assertion-violation 'jsonrpc:start "a connection has no terminal" options))
     (when (processes:options-separate-stderr options)
       (assertion-violation 'jsonrpc:start "a connection keeps standard error apart itself" options))
     (%check-framing 'jsonrpc:start framing)
     (let* ([c (%new-connection! name framing handlers #f)]
            [stderr (processes:line-receiver
                      (lambda (line end)
                        (unless (or (eof-object? line) (%connection-finished? c)) (%log! c (log-line "stderr: " line)))))])
       (%connection-process-set! c
         (guard (e [#t (jobs:stop! (%connection-job c)) (forget-connection! c) (raise e)])
           (processes:start (car command) (cdr command)
             (lambda (bytes end)
               (unless (%connection-finished? c)
                 (if (eof-object? bytes)
                     (%end-reading! c)
                     (jobs:send! (%connection-job c) bytes))))
             (lambda (status) (unless (%connection-finished? c) (%exited! c status)))
             (processes:options
               [directory (processes:options-directory options)]
               [environment (processes:options-environment options)]
               [query-on-exit #f])
             stderr)))
       (%connection-send-set! c (lambda (bytes) (processes:send! (%connection-process c) bytes)))
       (%connection-close-set! c (lambda () (processes:stop! (%connection-process c))))
       c)]))

(define (%events-log-size-changed size)
  (for-each
    (lambda (c)
      (unless (or (%connection-end-sent? c) (%connection-job-ended? c) (%connection-finished? c))
        (jobs:send! (%connection-job c) (if (> size 0) 'log-on 'log-off))))
    connections))

(define (%end-reading! c)
  (unless (%connection-end-sent? c)
    (%connection-end-sent?-set! c #t)
    (jobs:send! (%connection-job c) 'end)))

(define (%exited! c status)
  (%connection-running?-set! c #f)
  (%connection-status-set! c status)
  (%end-reading! c)
  (%finish-if-done! c))

(define (%job-ended! c)
  (%connection-job-ended?-set! c #t)
  (%finish-if-done! c))

(define (%take! c value)
  (%connection-inbox-set! c (append (%connection-inbox c) (list value)))
  (%drain! c))

(define (%drain! c)
  (let loop ()
    (when (and (pair? (%connection-inbox c)) (not (%connection-held? c)) (not (%connection-finished? c)))
      (let ([value (car (%connection-inbox c))])
        (%connection-inbox-set! c (cdr (%connection-inbox c)))
        (%parsed! c value)
        (loop))))
  (%finish-if-done! c))

;; The main loop runs tasks first in, first out, so the task spawned here
;; runs after the task just woken or spawned.
(define (%hold-for-task! c)
  (unless (or (%connection-held? c) (%connection-finished? c))
    (%connection-held?-set! c #t)
    (call-as-owner %self
      (lambda ()
        (spawn-task
          (lambda (restore)
            (call-with-cancellation-masked
              (lambda (restore)
                (%connection-held?-set! c #f)
                (%drain! c)))))))))

;; Answers still in the job when the program exits are delivered before
;; the waiting requests fail, so an exit after its last answer loses none.
(define (%finish-if-done! c)
  (when (and (not (%connection-running? c)) (%connection-job-ended? c) (null? (%connection-inbox c))
             (not (%connection-held? c)) (not (%connection-finished? c)))
    (%connection-finished?-set! c #t)
    (forget-connection! c)
    (let-values ([(ids waiting) (hashtable-entries (%connection-pending c))])
      (vector-for-each (lambda (p) (%fail! p (%ended c))) waiting))
    (let ([on-exit (handlers-exit (%connection-handlers c))])
      (when on-exit
        (%reporting (lambda () (call-as-owner (%connection-owner c) (lambda () (on-exit c (%connection-status c))))))))))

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

(define (%run-for p procedure value)
  (call-as-owner (%pending-owner p) (lambda () (spawn-task (lambda (restore) (procedure value))))))

(define (%parsed! c value)
  (case (vector-ref value 0)
    [(body)
     (%log! c (vector-ref value 1))
     (let ([message (guard (e [(json-rpc-error? e)
                               (%log! c (log-line "not a JSON-RPC message: " (condition-message e)))
                               #f])
                      (json->json-rpc-message (vector-ref value 2)))])
       (when message (%received! c message)))]
    [(not-json)
     (%log! c (vector-ref value 1))
     (%log! c (log-line "not JSON: " (vector-ref value 2)))]
    [(stray) (for-each (lambda (line) (%log! c line)) (vector-ref value 1))]
    [(cut) (%log! c (vector-ref value 1))]
    [(frame-error) (%frame-error! c (vector-ref value 1))]))

;; Only the first is reported, so a program that keeps writing stray
;; headers does not fill the echo area.
(define (%frame-error! c message)
  (%log! c (log-line "frame error: " message))
  (unless (%connection-frame-error-reported? c)
    (%connection-frame-error-reported?-set! c #t)
    (report (condition (make-warning) (make-who-condition 'jsonrpc)
              (make-message-condition (format "~a broke the framing: ~a; its events log has the rest"
                                        (%connection-name c) message))))))

(define (%received! c message)
  (cond
    [(json-rpc-response? message)
     (let ([p (hashtable-ref (%connection-pending c) (json-rpc-response-id message) #f)])
       (cond
         [(not p) (%log! c (format "no request waits for: ~s" (json-rpc-response-id message)))]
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
     (call-as-owner (%connection-owner c) (lambda () (spawn-task (lambda (restore) (%answer-request! c message)))))
     (%hold-for-task! c)]))

(define %answering-ids (make-weak-eq-hashtable))

;; LSP's RequestCancelled, the code a cancelled answer carries.
(define %request-cancelled-code -32800)

(define %answer-cancelled (string->uninterned-symbol "answer-cancelled"))

;; A task's winders run at each of its pauses, so what is forgotten when
;; the answer ends is forgotten on each way out rather than in an
;; after-thunk.
(define (%answer-request! c message)
  (let ([id (json-rpc-request-id message)] [method (json-rpc-request-method message)]
        [answer (handlers-request (%connection-handlers c))] [t (current-task)])
    (define (send-error! e) (when (%connection-running? c) (%send! c (make-json-rpc-error-response id e))))
    (define (forget!)
      (hashtable-delete! %answering-ids t)
      (when (eq? (hashtable-ref (%connection-answering c) id #f) t)
        (hashtable-delete! (%connection-answering c) id)))
    (cond
      [(not answer)
       (send-error! (make-json-rpc-error json-rpc-method-not-found-code (string-append "method not found: " method)))]
      [else
       (hashtable-set! %answering-ids t id)
       (hashtable-set! (%connection-answering c) id t)
       (let ([result (guard (e [(json-rpc-error? e) (forget!) (send-error! e) #f]
                               [(cancelled? e)
                                (forget!)
                                (when (eq? (cancelled-reason e) %answer-cancelled)
                                  (send-error! (make-json-rpc-error %request-cancelled-code "request cancelled")))
                                (raise e)]
                               [else
                                (forget!)
                                (report e)
                                (send-error! (make-json-rpc-error json-rpc-internal-error-code (%message-of e)))
                                #f])
                       (list (answer c method (json-rpc-request-params message))))])
         (when result
           (forget!)
           (when (%connection-running? c)
             (%send! c (make-json-rpc-response id (car result))))))])))

(define (answering-id)
  (let ([t (current-task)])
    (and t (hashtable-ref %answering-ids t #f))))

(define (cancel-answer! c id)
  (%check-connection 'jsonrpc:cancel-answer! c)
  (let ([t (hashtable-ref (%connection-answering c) id #f)])
    (when t (cancel-task t %answer-cancelled))))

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
  ((%connection-close c)))

(define (running? c)
  (%check-connection 'jsonrpc:running? c)
  (%connection-running? c))

(define (connection-name c)
  (%check-connection 'jsonrpc:connection-name c)
  (%connection-name c))

(define (connection-process c)
  (%check-connection 'jsonrpc:connection-process c)
  (or (%connection-process c)
      (assertion-violation 'jsonrpc:connection-process "a connection jsonrpc:open made has no process" c)))

(define (connection? v) (is-connection? v))

(define (pending? v) (is-pending? v))

(define (make-events-log name)
  (unless (string? name)
    (assertion-violation 'jsonrpc:make-events-log "not a string" name))
  (new-events-log name #t))

(define (events-log? v) (is-events-log? v))

(define (events-buffer c-or-log)
  (cond
    [(is-connection? c-or-log) (log-buffer (%connection-events c-or-log))]
    [(is-events-log? c-or-log) (log-buffer c-or-log)]
    [else (assertion-violation 'jsonrpc:events-buffer "neither a jsonrpc connection nor an events log" c-or-log)]))


(hooks:add! events-mode-hook %no-revert)

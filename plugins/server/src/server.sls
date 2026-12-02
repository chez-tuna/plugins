#!tuna
(import (plugins) (plugins conditions) (options) (ask) (jsonrpc) (json-rpc) (unix-socket) (server client)
        (only (tuna version) tuna-version))

(define %self (current-owner))

(options:define-option socket-file #f (lambda (v) (or (not v) (and (string? v) (path-absolute? v))))
  "#f, or the absolute path of the socket file to listen on in place of the one Tuna's data folder names, as Emacs's server-name."
  (lambda (v) (%listen-where-asked!)))

(define (%hex64 n)
  (let ([s (number->string n 16)])
    (string-append (make-string (fx- 16 (string-length s)) #\0) (string-downcase s))))

;; Each run of Tuna with one data folder is the same instance, at another
;; time, so the programs it started reach the next run at the same path.
(define %instance-key
  (let ([prime #x100000001b3] [mask #xffffffffffffffff])
    (%hex64
      (fold-left (lambda (hash byte) (bitwise-and (* (bitwise-xor hash byte) prime) mask))
                 #xcbf29ce484222325 (bytevector->u8-list (string->utf8 (plugins:data-folder)))))))

(define (%default-path) (string-append (server/client:socket-folder) "/" %instance-key))

(define %started (time-second (current-time 'time-utc)))

(define %events (jsonrpc:make-events-log "server"))

(define %uid (begin (load-shared-object #f) ((foreign-procedure "getuid" () unsigned-32))))

(define (%make-folders! folder)
  (unless (or (string=? folder "") (file-directory? folder))
    (%make-folders! (path-parent folder))
    (mkdir folder #o700)))

;; Anyone who can open the socket's folder can connect, and so run code as
;; the user, so it must be the user's alone, as Emacs's
;; server-ensure-safe-dir asks.
(define (%unsafe-folder folder)
  (let ([found (server/client:owner-and-mode folder)])
    (cond
      [(not found) "it is missing"]
      [(not (fx= (fxand (cdr found) #o170000) #o040000)) "it is not a folder"]
      [(not (= (car found) %uid)) (format "it belongs to user ~a" (car found))]
      [(not (fx= (fxand (cdr found) #o777) #o700)) (format "its mode is ~o, not 700" (fxand (cdr found) #o777))]
      [else #f])))

;; Without XDG_RUNTIME_DIR the folders go in one every user may write,
;; where another user could make tuna-UID first and put what they like
;; below it, as Emacs checks its own folder there.
(define (%folders-to-check path)
  (let ([folder (path-parent path)] [runtime (getenv "XDG_RUNTIME_DIR")])
    (if (or (socket-file) (and runtime (fx> (string-length runtime) 0)))
        (list folder)
        (list (path-parent (path-parent folder)) (path-parent folder) folder))))

(define (%unsafe-folders path)
  (exists (lambda (folder) (let ([why (%unsafe-folder folder)]) (and why (cons folder why))))
          (%folders-to-check path)))

(define (%refuse! message . irritants)
  (report (condition (make-warning) (make-who-condition 'server)
            (make-message-condition (apply format message irritants)))))

;; The server's threads run this code, so none of it may be a top-level
;; definition, which can change under a running thread.
(module %transport
  (listen! stop-listening! listening-path start-remote! send-to! shut! remote-last-eval remote-last-eval-set!
   remote-evals remote-evals-set! remotes shut-down-all!)

  (define-record-type listener
    (sealed #t)
    (fields socket path))

  (define current #f)

  ;; The mutex guards outbox, closing? and left, the threads still using
  ;; the socket; the last to end closes it.
  (define-record-type remote
    (sealed #t)
    (fields socket mutex wake (mutable outbox) (mutable closing?) (mutable left)
            (mutable last-eval) (mutable evals))
    (protocol (lambda (new) (lambda (socket) (new socket (make-mutex) (make-condition) '() #f 2 #f '())))))

  (define remotes (make-eq-hashtable))

  (define-syntax with-remote-lock
    (syntax-rules ()
      [(_ r e1 e2 ...)
       (call-with-cancellation-masked (lambda (restore) (with-mutex (remote-mutex r) e1 e2 ...)))]))

  (define (listening-path) (and current (listener-path current)))

  (define (taken? path)
    (guard (e [(and (unix-socket-error? e) (eq? (unix-socket-error-errno e) 'econnrefused)) #f])
      (unix-socket-close! (unix-connect path))
      #t))

  (define (listen! path)
    (let ([folder (path-parent path)])
      (%make-folders! folder)
      (cond
        [(%unsafe-folders path)
         => (lambda (found) (%refuse! "not listening at ~a: the folder ~a is not safe: ~a" path (car found) (cdr found)))]
        [(and (file-exists? path) (taken? path))
         (%refuse! "not listening at ~a: another Tuna listens there" path)]
        [else
         (delete-file path #f)
         (let ([s (unix-listen path)])
           (chmod path #o600)
           (set! current (make-listener s path))
           (putenv "TUNA_SOCKET" path)
           (let ([l current]) (fork-task (lambda (restore) (accept-loop l)))))])))

  ;; Shutting the socket down returns the thread waiting in accept, which
  ;; then closes it.
  (define (stop-listening!)
    (let ([l current])
      (when l
        (set! current #f)
        (unsetenv "TUNA_SOCKET")
        (unix-socket-shutdown! (listener-socket l))
        (delete-file (listener-path l) #f))))

  (define unsetenv (foreign-procedure "unsetenv" (string) int))

  (define (accept-loop l)
    (let loop ()
      (let ([s (guard (e [(unix-socket-error? e) #f]) (unix-socket-accept (listener-socket l)))])
        (when s
          (let ([peer (guard (e [(unix-socket-error? e) #f]) (unix-socket-peer-credentials s))])
            (if (and peer (= (unix-credentials-uid peer) %uid))
                (spawn-task (lambda (restore) (%accepted! s (unix-credentials-pid peer))))
                (begin
                  (unix-socket-close! s)
                  (spawn-task
                    (lambda (restore)
                      (%refuse! "refused a connection from user ~a" (if peer (unix-credentials-uid peer) "unknown")))))))
          (loop))))
    (unix-socket-close! (listener-socket l)))

  (define (start-remote! s c)
    (let ([r (make-remote s)])
      (hashtable-set! remotes c r)
      (fork-task (lambda (restore) (read-loop r c)))
      (fork-task (lambda (restore) (write-loop r)))
      r))

  (define (send-to! r bytes)
    (with-remote-lock r
      (unless (remote-closing? r)
        (remote-outbox-set! r (cons bytes (remote-outbox r)))
        (condition-signal (remote-wake r)))))

  ;; Shutting the socket down ends both threads' waits on it.
  (define (shut! r)
    (with-remote-lock r
      (remote-closing?-set! r #t)
      (condition-broadcast (remote-wake r))
      (when (fx> (remote-left r) 0)
        (guard (e [(unix-socket-error? e) (void)]) (unix-socket-shutdown! (remote-socket r))))))

  (define (shut-down-all!)
    (vector-for-each shut! (hashtable-values remotes)))

  (define (thread-ended! r)
    (with-mutex (remote-mutex r)
      (remote-left-set! r (fx- (remote-left r) 1))
      (when (fx= (remote-left r) 0) (unix-socket-close! (remote-socket r)))))

  (define (read-loop r c)
    (let loop ()
      (let ([bytes (guard (e [(i/o-error? e) (eof-object)]) (unix-socket-receive (remote-socket r) 65536))])
        (if (eof-object? bytes)
            (begin
              (with-mutex (remote-mutex r)
                (remote-closing?-set! r #t)
                (condition-broadcast (remote-wake r)))
              (spawn-task (lambda (restore) (jsonrpc:ended! c 'closed)))
              (thread-ended! r))
            (begin
              (spawn-task (lambda (restore) (jsonrpc:receive! c bytes)))
              (loop))))))

  (define (write-loop r)
    (let loop ()
      (let ([work (with-mutex (remote-mutex r)
                    (let wait ()
                      (cond
                        [(remote-closing? r) #f]
                        [(pair? (remote-outbox r))
                         (let ([work (reverse (remote-outbox r))])
                           (remote-outbox-set! r '())
                           work)]
                        [else (condition-wait (remote-wake r) (remote-mutex r)) (wait)])))])
        (when (and work
                   (guard (e [(i/o-error? e) #f])
                     (for-each (lambda (bytes) (unix-socket-send (remote-socket r) bytes)) work)
                     #t))
          (loop))))
    (shut! r)
    (thread-ended! r)))

(import %transport)

(define (address) (listening-path))

;; An option changes in the task of whoever sets it, and the threads and
;; connections the server makes must be its own.
(define (%listen-where-asked!)
  (let ([path (or (socket-file) (%default-path))])
    (unless (equal? path (listening-path))
      (call-as-owner %self
        (lambda ()
          (stop-listening!)
          (guard (e [(not (cancelled? e)) (report e)])
            (listen! path)))))))

;;; Connections

(define (%accepted! s pid)
  (let ([r #f])
    (let ([c (jsonrpc:open (format "remote ~a" pid)
               (lambda (bytes) (send-to! r bytes))
               (lambda () (shut! r))
               (jsonrpc:handlers [request %answer] [notification %notified] [exit %ended])
               (jsonrpc:framing lines)
               %events)])
      (set! r (start-remote! s c)))))

(define (%ended c status)
  (let ([r (hashtable-ref remotes c #f)])
    (when r
      (hashtable-delete! remotes c)
      (for-each (lambda (id) (jsonrpc:cancel-answer! c id)) (remote-evals r)))))

(define (%notified c method params)
  (when (string=? method "$/cancelRequest")
    (let ([id (and (list? params) (assoc "id" params))])
      (when id (jsonrpc:cancel-answer! c (cdr id))))))

(define (%answer c method params)
  (cond
    [(string=? method "describe") (%describe)]
    [(string=? method "eval") (%evaluate c params)]
    [else (raise (make-json-rpc-error json-rpc-method-not-found-code (string-append "method not found: " method)))]))

(define (%describe)
  `(("pid" . ,(get-process-id))
    ("version" . ,tuna-version)
    ("configuration" . ,(plugins:configuration-file))
    ("directory" . ,(current-directory))
    ("started" . ,%started)
    ("methods" . #("describe" "eval"))))

(define (%param params key)
  (let ([entry (and (list? params) (for-all pair? params) (assoc key params))])
    (and entry (cdr entry))))

(define (%evaluate c params)
  (let ([r (hashtable-ref remotes c #f)] [id (jsonrpc:answering-id)] [code (%param params "code")]
        [module (%param params "module")])
    (unless r
      (raise (make-json-rpc-error json-rpc-internal-error-code "the connection has ended")))
    (unless (string? code)
      (raise (make-json-rpc-error json-rpc-invalid-params-code "eval needs code, a string")))
    (unless (or (not module) (string? module))
      (raise (make-json-rpc-error json-rpc-invalid-params-code "module must be a string")))
    (let ([before (remote-last-eval r)])
      (remote-last-eval-set! r (current-task))
      (remote-evals-set! r (cons id (remote-evals r)))
      (let ([result (guard (e [#t (remote-evals-set! r (remove id (remote-evals r))) (raise e)])
                      (when before (join-task before))
                      (%run c id code module))])
        (remote-evals-set! r (remove id (remote-evals r)))
        result))))

;; A warning is the client's to read, beside the output, as the console
;; writes it; reported in Tuna it would reach no one who asked.
(define (%run c id code module)
  (let ([out (%output-port c id "out")] [err (%output-port c id "err")])
    (define (flush!) (flush-output-port out) (flush-output-port err))
    (guard (e [(or (cancelled? e) (json-rpc-error? e)) (raise e)]
              [else (flush!) (raise (%raised e))])
      (let ([results (parameterize ([current-output-port out] [current-error-port err]
                                   [current-input-port (open-input-string "")])
                      (with-exception-handler
                        (lambda (c)
                          (if (and (warning? c) (not (serious-condition? c)))
                              (begin (fresh-line err) (put-string err (condition-text c)) (newline err))
                              (raise-continuable c)))
                        (lambda () (%asking-told c id (lambda () (%evaluate-forms code module))))))])
        (flush!)
        `(("values" . ,(list->vector
                         (map (lambda (v) (parameterize ([print-graph #t]) (format "~s" v)))
                              (remp (lambda (v) (eq? v (void))) results)))))))))

(define (%evaluate-forms code module)
  (let ([evaluate (if module
                      (let ([name (%module-name module)])
                        (lambda (form) (eval-in-module form name)))
                      (lambda (form) (call-as-owner (plugins:repl-owner) (lambda () (plugins:eval-form form)))))]
        [p (open-input-string code)])
    (let loop ([results '()])
      (let ([form (read p)])
        (if (eof-object? form)
            results
            (loop (call-with-values (lambda () (evaluate form)) list)))))))

(define (%module-name text)
  (let ([name (guard (e [#t #f]) (read (open-input-string text)))])
    (unless (and (pair? name) (list? name) (for-all symbol? name) (member name (loaded-modules)))
      (raise (make-json-rpc-error json-rpc-invalid-params-code (format "~a is not a loaded module" text))))
    name))

(define (%raised e)
  (make-json-rpc-error -32000 (condition-text e)
    `(("who" . ,(if (and (condition? e) (who-condition? e)) (format "~a" (condition-who e)) 'null))
      ("message" . ,(if (and (condition? e) (message-condition? e)) (condition-message e) 'null))
      ("irritants" . ,(list->vector
                        (map (lambda (x) (parameterize ([print-graph #t]) (format "~s" x)))
                             (if (and (condition? e) (irritants-condition? e)) (condition-irritants e) '())))))))

(define %main-thread (get-thread-id))

;; A thread the code forks inherits the port, but only the main thread
;; may send, so such a thread writes to the console instead.
(define (%output-port c id stream)
  (make-custom-textual-output-port (string-append "remote " stream)
    (lambda (text start count)
      (let ([piece (substring text start (fx+ start count))])
        (if (eqv? (get-thread-id) %main-thread)
            (jsonrpc:notify c "output" `(("id" . ,id) ("stream" . ,stream) ("text" . ,piece)))
            (put-string (if (string=? stream "err") (console-error-port) (console-output-port)) piece)))
      count)
    #f #f #f))

(define-syntax %reader-options
  (syntax-rules ()
    [(_ wrap body ...)
     (options:with ([ask:file-name-reader (wrap (ask:file-name-reader))]
                    [ask:line-reader (wrap (ask:line-reader))]
                    [ask:choice-reader (wrap (ask:choice-reader))]
                    [ask:line-with-candidates-reader (wrap (ask:line-with-candidates-reader))]
                    [ask:number-reader (wrap (ask:number-reader))]
                    [ask:yes-or-no-reader (wrap (ask:yes-or-no-reader))]
                    [ask:y-or-n-reader (wrap (ask:y-or-n-reader))]
                    [ask:password-reader (wrap (ask:password-reader))]
                    [ask:multiple-choice-reader (wrap (ask:multiple-choice-reader))])
       body ...)]))

;; The question is the user's, asked in Tuna as ever; the client learns
;; only that Tuna waits and why. A task's winders run at each of its
;; pauses, and a reader pauses, so the end is told on each way out rather
;; than in an after-thunk.
(define (%asking-told c id thunk)
  (define (wrap reader)
    (lambda (question . rest)
      (jsonrpc:notify c "asking" `(("id" . ,id) ("question" . ,question)))
      (let ([answer (guard (e [#t (jsonrpc:notify c "answered" `(("id" . ,id))) (raise e)])
                      (apply reader question rest))])
        (jsonrpc:notify c "answered" `(("id" . ,id)))
        answer)))
  (%reader-options wrap (thunk)))

;;; Starting and ending

(call-as-owner %self (lambda () (spawn-task (lambda (restore) (%listen-where-asked!)))))

(on-exit
  (lambda ()
    (stop-listening!)
    (shut-down-all!)))

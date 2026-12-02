#!tuna
(import (json) (json-rpc) (json-rpc framing) (unix-socket) (only (tuna version) tuna-version))

(define (%variable name)
  (let ([value (getenv name)])
    (and value (fx> (string-length value) 0) value)))

(define %uid (begin (load-shared-object #f) (foreign-procedure "getuid" () unsigned-32)))

(define %lstat (foreign-procedure "lstat" (string uptr) int))

;; Offsets in x86-64 Linux's struct stat, the only layout Tuna is built
;; for.
(define (owner-and-mode path)
  (let ([buffer (foreign-alloc 144)])
    (let ([result (and (fx= (%lstat path buffer) 0)
                       (cons (foreign-ref 'unsigned-32 buffer 28) (foreign-ref 'unsigned-32 buffer 24)))])
      (foreign-free buffer)
      result)))

(define (socket-folder)
  (string-append
    (or (%variable "XDG_RUNTIME_DIR")
        (format "~a/tuna-~a" (or (%variable "TMPDIR") "/tmp") (%uid)))
    "/tuna/server"))

;; The readers are threads of Chez's own, which no task runs: one waits in
;; a read of standard input, where no stop reaches it, so exit must not
;; wait for them. What they read waits in an inbox for a task on the main
;; thread.
(module %streams (make-inbox inbox-take! start-reading-lines! start-reading-pieces! bad-line? bad-line-text pause)
  (import (only (chezscheme) fork-thread with-mutex sleep with-interrupts-disabled))

  (define-record-type inbox
    (sealed #t)
    (fields mutex (mutable items) (mutable waiting))
    (protocol (lambda (new) (lambda () (new (make-mutex) '() #f)))))

  (define-record-type bad-line
    (sealed #t)
    (fields text))

  (define busy (list 'busy))

  ;; A cancel can land anywhere in code on the main thread, so the main
  ;; thread holds the mutex only with interrupts disabled. A blocked
  ;; acquire with interrupts disabled would keep a collection waiting for
  ;; the main thread, so it only tries the mutex, which a reader holds for
  ;; a few instructions at a time.
  (define-syntax with-mutex-on-main-thread
    (syntax-rules ()
      [(_ m e1 e2 ...)
       (let retry ()
         (let ([v (with-interrupts-disabled
                    (if (mutex-acquire m #f)
                        (let ([v (begin e1 e2 ...)])
                          (mutex-release m)
                          v)
                        busy))])
           (if (eq? v busy) (retry) v)))]))

  (define (inbox-put! box item)
    (let ([resume (with-mutex (inbox-mutex box)
                    (inbox-items-set! box (append (inbox-items box) (list item)))
                    (let ([w (inbox-waiting box)])
                      (inbox-waiting-set! box #f)
                      w))])
      (when resume (resume void))))

  (define (inbox-take! box)
    (let ([m (inbox-mutex box)])
      (let loop ()
        (let ([taken (with-mutex-on-main-thread m
                       (let ([items (inbox-items box)])
                         (and (pair? items)
                              (begin (inbox-items-set! box (cdr items)) items))))])
          (if taken
              (car taken)
              (begin
                (suspend
                  (lambda (resume)
                    (when (with-mutex-on-main-thread m
                            (or (pair? (inbox-items box))
                                (begin (inbox-waiting-set! box resume) #f)))
                      (resume void))))
                (loop)))))))

  (define (start-reading-pieces! read-piece take-piece box)
    (fork-thread
      (lambda ()
        (let loop ()
          (let ([piece (guard (e [#t (eof-object)]) (read-piece))])
            (if (eof-object? piece)
                (inbox-put! box piece)
                (begin
                  (for-each (lambda (item) (inbox-put! box item)) (take-piece piece))
                  (loop))))))))

  (define (start-reading-lines! read-piece box)
    (let ([reader (make-line-reader)])
      (start-reading-pieces! read-piece
        (lambda (piece)
          (map (lambda (line)
                 (guard (e [#t (make-bad-line (utf8->string (car line)))])
                   (bytevector->json (car line))))
               (line-reader-read! reader piece)))
        box)))

  (define (pause seconds)
    (suspend
      (lambda (resume)
        (fork-thread
          (lambda ()
            (sleep (make-time 'time-duration (exact (round (* (- seconds (floor seconds)) 1e9))) (exact (floor seconds))))
            (resume void)))))))

(import %streams)

(define (%ref object key)
  (let ([entry (and (list? object) (for-all pair? object) (assoc key object))])
    (and entry (cdr entry))))

(define-condition-type %&not-own &error %make-not-own %not-own?)

;; Code sent to another user's socket would be theirs to read, and its
;; answer theirs to forge, so the folder and whoever answers must be the
;; user's, as emacsclient refuses a folder not the user's.
(define (%connect path)
  (let ([folder (owner-and-mode (path-parent path))])
    (when (and folder (not (= (car folder) (%uid))))
      (raise (condition (%make-not-own)
               (make-message-condition (format "~a is not this user's Tuna: its folder belongs to user ~a" path (car folder))))))
    (let* ([s (unix-connect path)]
           [peer (guard (e [(unix-socket-error? e) (unix-socket-close! s) (raise e)]) (unix-socket-peer-credentials s))])
      (unless (= (unix-credentials-uid peer) (%uid))
        (unix-socket-close! s)
        (raise (condition (%make-not-own)
                 (make-message-condition
                   (format "~a is not this user's Tuna: user ~a answers there" path (unix-credentials-uid peer))))))
      s)))

(define (%send! s message)
  (unix-socket-send s (body->line (json-rpc-message->bytevector message))))

;; A Tuna that answers nothing within the time is passed over, so one
;; whose main thread is busy does not hold up a listing.
(define (%describe path)
  (guard (e [(unix-socket-error? e)
             (when (eq? (unix-socket-error-errno e) 'econnrefused) (delete-file path #f))
             #f]
            [(%not-own? e) #f])
    (let ([s (%connect path)] [reader (make-line-reader)])
      (define (answer)
        (and (unix-socket-wait-input s 2)
             (let ([piece (unix-socket-receive s 65536)])
               (and (not (eof-object? piece))
                    (or (exists
                          (lambda (line)
                            (let ([m (guard (e [#t #f]) (bytevector->json-rpc-message (car line)))])
                              (and m (json-rpc-response? m) (eqv? (json-rpc-response-id m) 1)
                                   (not (json-rpc-response-error m))
                                   (json-rpc-response-result m))))
                          (line-reader-read! reader piece))
                        (answer))))))
      (let ([result (guard (e [#t #f])
                      (%send! s (make-json-rpc-request 1 "describe"))
                      (answer))])
        (unix-socket-shutdown! s)
        (unix-socket-close! s)
        result))))

(define (%running)
  (let ([folder (socket-folder)])
    (if (file-directory? folder)
        (filter values
          (map (lambda (name)
                 (let* ([path (string-append folder "/" name)] [description (%describe path)])
                   (and description (cons path description))))
               (sort string<? (directory-list folder))))
        '())))

(define (%time-text seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d"
      (date-year d) (date-month d) (date-day d) (date-hour d) (date-minute d) (date-second d))))

(define (%list-text tunas)
  (apply string-append
    "PID\tSTARTED\tFOLDER\tCONFIGURATION\tSOCKET\n"
    (map (lambda (tuna)
           (let ([d (cdr tuna)])
             (format "~a\t~a\t~a\t~a\t~a\n" (%ref d "pid") (%time-text (%ref d "started"))
               (%ref d "directory") (%ref d "configuration") (car tuna))))
         tunas)))

(define (%digits? s)
  (and (fx> (string-length s) 0) (for-all char-numeric? (string->list s))))

(define (%pid-socket pid)
  (let ([found (find (lambda (tuna) (eqv? (%ref (cdr tuna) "pid") pid)) (%running))])
    (and found (car found))))

(define (%reachable? path)
  (guard (e [(unix-socket-error? e) #f] [(%not-own? e) #t])
    (unix-socket-close! (%connect path))
    #t))

(define (%target-path target wait?)
  (cond
    [(and (string? target) (%digits? target))
     (let ([pid (string->number target)])
       (let loop ()
         (or (%pid-socket pid)
             (and wait? (file-directory? (format "/proc/~a" pid))
                  (begin (pause 0.1) (loop))))))]
    [(or target (%variable "TUNA_SOCKET"))
     => (lambda (path)
          (if wait?
              (let loop ()
                (if (%reachable? path)
                    path
                    (begin (pause 0.1) (loop))))
              path))]
    [else #f]))

(define-record-type (%request %make-request %request?)
  (sealed #t)
  (fields to list? module wait? mcp? code))

(define-condition-type %&usage &error %make-usage %usage?)

(define (%usage-error text . irritants)
  (raise (condition (%make-usage) (make-message-condition (apply format text irritants)))))

(define (%flag-value flag argument)
  (let ([n (string-length flag)])
    (and (fx> (string-length argument) n) (string=? flag (substring argument 0 n))
         (substring argument n (string-length argument)))))

(define (%parse arguments)
  (let loop ([arguments arguments] [to #f] [list? #f] [module #f] [wait? #f] [mcp? #f])
    (define (done code) (%make-request to list? module wait? mcp? code))
    (cond
      [(null? arguments) (done #f)]
      [(string=? (car arguments) "--") (done (if (null? (cdr arguments)) #f (cdr arguments)))]
      [(%flag-value "--to=" (car arguments)) => (lambda (v) (loop (cdr arguments) v list? module wait? mcp?))]
      [(%flag-value "--module=" (car arguments)) => (lambda (v) (loop (cdr arguments) to list? v wait? mcp?))]
      [(string=? (car arguments) "--list") (loop (cdr arguments) to #t module wait? mcp?)]
      [(string=? (car arguments) "--wait") (loop (cdr arguments) to list? module #t mcp?)]
      [(string=? (car arguments) "--mcp") (loop (cdr arguments) to list? module wait? #t)]
      [(and (fx> (string-length (car arguments)) 2) (string=? "--" (substring (car arguments) 0 2)))
       (%usage-error "tuna --remote: unknown flag ~a" (car arguments))]
      [else (done arguments)])))

(define (%join-code arguments)
  (apply string-append (cdr (apply append (map (lambda (a) (list " " a)) arguments)))))

(define (%error-port) (console-error-port))

(define (%say text)
  (let ([p (%error-port)])
    (put-string p text)
    (flush-output-port p)))

(define (%no-target-text)
  (string-append "No Tuna named: pass --to=PID or --to=PATH, or run inside a Tuna, which sets TUNA_SOCKET. Running Tunas:\n"
                 (%list-text (%running))))

(define (%read-standard-input)
  (let ([box (make-inbox)] [in (standard-input-port)])
    (start-reading-pieces! (lambda () (get-bytevector-some in)) list box)
    (let loop ([pieces '()])
      (let ([piece (inbox-take! box)])
        (if (eof-object? piece)
            (utf8->string (apply %bytevector-append (reverse pieces)))
            (loop (cons piece pieces)))))))

(define (%bytevector-append . parts)
  (let ([out (make-bytevector (apply + (map bytevector-length parts)))])
    (let loop ([parts parts] [at 0])
      (if (null? parts)
          out
          (begin
            (bytevector-copy! (car parts) 0 out at (bytevector-length (car parts)))
            (loop (cdr parts) (+ at (bytevector-length (car parts)))))))))

(define (%eval-params code module client)
  (append (list (cons "code" code) (cons "client" client))
          (if module (list (cons "module" module)) '())))

(define (%error-text e)
  (let ([text (if (message-condition? e) (condition-message e) "error")])
    (if (eqv? (json-rpc-error-code e) -32800) "the evaluation was cancelled" text)))

;; A connection Tuna refuses has lost its Tuna, so its socket file goes.
(define (%evaluation path code module client on-connected on-notification)
  (guard (e [(unix-socket-error? e)
             (when (eq? (unix-socket-error-errno e) 'econnrefused) (delete-file path #f))
             (values 'unreachable (format "cannot reach Tuna at ~a: ~a" path (unix-socket-error-errno e)))]
            [(%not-own? e) (values 'unreachable (condition-message e))])
    (let ([s (%connect path)] [box (make-inbox)])
      (on-connected s)
      (start-reading-lines! (lambda () (unix-socket-receive s 65536)) box)
      (%send! s (make-json-rpc-request 1 "eval" (%eval-params code module client)))
      (let loop ()
        (let ([item (inbox-take! box)])
          (cond
            [(eof-object? item)
             (unix-socket-close! s)
             (values 'ended "the connection to Tuna ended before its answer")]
            [(bad-line? item) (loop)]
            [else
             (let ([m (guard (e [#t #f]) (json->json-rpc-message item))])
               (cond
                 [(and m (json-rpc-notification? m))
                  (on-notification (json-rpc-notification-method m) (json-rpc-notification-params m))
                  (loop)]
                 [(and m (json-rpc-response? m) (eqv? (json-rpc-response-id m) 1))
                  (%close-after-reader! s box)
                  (if (json-rpc-response-error m)
                      (values 'raised (%error-text (json-rpc-response-error m)))
                      (values 'returned (vector->list (%ref (json-rpc-response-result m) "values"))))]
                 [else (loop)]))]))))))

;; The socket is closed only once its reader has seen the end, since a
;; closed descriptor's number may be given at once to another file.
(define (%close-after-reader! s box)
  (unix-socket-shutdown! s)
  (let drain () (unless (eof-object? (inbox-take! box)) (drain)))
  (unix-socket-close! s))

(define (%cancel! s)
  (guard (e [#t (void)])
    (%send! s (make-json-rpc-notification "$/cancelRequest" '(("id" . 1))))))

;; Ctrl-C while the code is still being read ends the client as it ends any
;; Tuna; only once the code is sent does it cancel.
(define (%evaluate-here path request)
  (let ([out (current-output-port)] [err (%error-port)] [at-line-start? #t] [interrupts 0] [socket #f]
        [code (or (and (%request-code request) (%join-code (%request-code request))) (%read-standard-input))])
    (define (show! port text)
      (put-string port text)
      (flush-output-port port)
      (when (and (eq? port out) (fx> (string-length text) 0))
        (set! at-line-start? (char=? (string-ref text (fx- (string-length text) 1)) #\newline))))
    (register-signal-handler 2
      (lambda (signal)
        (set! interrupts (+ interrupts 1))
        (when socket
          (if (= interrupts 1)
              (%cancel! socket)
              (guard (e [#t (void)]) (unix-socket-shutdown! socket))))))
    (let-values ([(how detail)
                  (%evaluation path code (%request-module request) "tuna --remote"
                    (lambda (s) (set! socket s))
                    (lambda (method params)
                      (cond
                        [(string=? method "output")
                         (show! (if (equal? (%ref params "stream") "err") err out) (or (%ref params "text") ""))]
                        [(string=? method "asking")
                         (show! err (format "Tuna asks: ~a (answer in Tuna)\n" (%ref params "question")))])))])
      (case how
        [(returned)
         (unless (or at-line-start? (null? detail)) (show! out "\n"))
         (for-each (lambda (v) (show! out v) (show! out "\n")) detail)
         0]
        [(raised)
         (unless at-line-start? (show! out "\n"))
         (show! err (string-append "! " detail "\n"))
         1]
        [else (%say (string-append "tuna: " detail "\n")) 2]))))

;;; The Model Context Protocol bridge

(define %tools
  (vector
    `(("name" . "tuna_eval")
      ("description" . "Evaluates Scheme code in a running Tuna, as its REPL or inside a module, and returns what it writes and its values. Without tuna, it reaches the Tuna this bridge runs in.")
      ("inputSchema"
       ("type" . "object")
       ("properties"
        ("code" ("type" . "string") ("description" . "Scheme forms, evaluated in order"))
        ("module" ("type" . "string") ("description" . "A loaded module to evaluate inside, such as (files)"))
        ("tuna" ("type" . "integer") ("description" . "The process id of the Tuna to reach, from tuna_list")))
       ("required" . #("code"))))
    `(("name" . "tuna_list")
      ("description" . "Lists the running Tunas this user can reach: process id, start time, folder, configuration and socket.")
      ("inputSchema" ("type" . "object") ("properties")))))

(define %protocol-version "2025-06-18")

(define-record-type (%call %make-call %call?)
  (sealed #t)
  (fields (mutable socket) (mutable cancelled?))
  (protocol (lambda (new) (lambda () (new #f #f)))))

(define (%serve-mcp request)
  (let ([out (standard-output-port)] [calls (make-hashtable equal-hash equal?)] [box (make-inbox)]
        [in (standard-input-port)])
    (define (send! message)
      (put-bytevector out (body->line (json-rpc-message->bytevector message)))
      (flush-output-port out))
    (define (result! id text error?)
      (send! (make-json-rpc-response id
               `(("content" . #((("type" . "text") ("text" . ,text)))) ("isError" . ,error?)))))
    (define (target tuna)
      (cond
        [(and (integer? tuna) (exact? tuna)) (%pid-socket tuna)]
        [(and (string? tuna) (%digits? tuna)) (%pid-socket (string->number tuna))]
        [else (%target-path (%request-to request) #f)]))
    (define (evaluate! id call arguments token)
      (let ([path (target (%ref arguments "tuna"))] [code (%ref arguments "code")] [text '()] [progress 0])
        (define (add! piece)
          (set! text (cons piece text))
          (when token
            (set! progress (+ progress 1))
            (send! (make-json-rpc-notification "notifications/progress"
                     `(("progressToken" . ,token) ("progress" . ,progress) ("message" . ,piece))))))
        (cond
          [(%call-cancelled? call) (hashtable-delete! calls id)]
          [(not (string? code)) (hashtable-delete! calls id) (result! id "tuna_eval needs code, a string" #t)]
          [(not path) (hashtable-delete! calls id) (result! id (%no-target-text) #t)]
          [else
           (let-values ([(how detail)
                         (%evaluation path code (let ([m (%ref arguments "module")]) (and (string? m) m)) "MCP"
                           (lambda (s) (%call-socket-set! call s))
                           (lambda (method params)
                             (cond
                               [(string=? method "output") (add! (or (%ref params "text") ""))]
                               [(string=? method "asking")
                                (add! (format "Tuna asks: ~a (answer in Tuna)\n" (%ref params "question")))])))])
             (hashtable-delete! calls id)
             (unless (%call-cancelled? call)
               (let ([output (apply string-append (reverse text))])
                 (case how
                   [(returned)
                    (result! id (apply string-append output
                                  (if (or (string=? output "") (null? detail)
                                          (char=? (string-ref output (fx- (string-length output) 1)) #\newline))
                                      ""
                                      "\n")
                                  (map (lambda (v) (string-append v "\n")) detail))
                      #f)]
                   [(raised) (result! id (string-append output "! " detail "\n") #t)]
                   [else (result! id detail #t)]))))])))
    (define (answer! m)
      (let ([id (json-rpc-request-id m)] [params (json-rpc-request-params m)])
        (case (string->symbol (json-rpc-request-method m))
          [(initialize)
           (send! (make-json-rpc-response id
                    `(("protocolVersion" . ,(or (%ref params "protocolVersion") %protocol-version))
                      ("capabilities" ("tools"))
                      ("serverInfo" ("name" . "tuna") ("version" . ,tuna-version)))))]
          [(ping) (send! (make-json-rpc-response id '()))]
          [(tools/list) (send! (make-json-rpc-response id `(("tools" . ,%tools))))]
          [(tools/call)
           (let ([name (%ref params "name")] [arguments (or (%ref params "arguments") '())]
                 [token (%ref (%ref params "_meta") "progressToken")])
             (cond
               [(equal? name "tuna_eval")
                (let ([call (%make-call)])
                  (hashtable-set! calls id call)
                  (spawn-task (lambda (restore) (evaluate! id call arguments token))))]
               [(equal? name "tuna_list") (result! id (%list-text (%running)) #f)]
               [else (send! (make-json-rpc-error-response id
                              (make-json-rpc-error json-rpc-invalid-params-code (format "no tool named ~a" name))))]))]
          [else
           (send! (make-json-rpc-error-response id
                    (make-json-rpc-error json-rpc-method-not-found-code
                      (string-append "method not found: " (json-rpc-request-method m)))))])))
    (define (notified! m)
      (when (string=? (json-rpc-notification-method m) "notifications/cancelled")
        (let ([call (hashtable-ref calls (%ref (json-rpc-notification-params m) "requestId") #f)])
          (when call
            (%call-cancelled?-set! call #t)
            (when (%call-socket call) (%cancel! (%call-socket call)))))))
    (start-reading-lines! (lambda () (get-bytevector-some in)) box)
    (let loop ()
      (let ([item (inbox-take! box)])
        (cond
          [(eof-object? item) 0]
          [(bad-line? item)
           (send! (make-json-rpc-error-response 'null (make-json-rpc-error json-rpc-parse-error-code "not JSON")))
           (loop)]
          [else
           (let ([m (guard (e [(json-rpc-error? e) e]) (json->json-rpc-message item))])
             (cond
               [(json-rpc-request? m) (answer! m)]
               [(json-rpc-notification? m) (notified! m)]
               [(json-rpc-error? m) (send! (make-json-rpc-error-response 'null m))])
             (loop))])))))

(define (run arguments)
  (unless (and (list? arguments) (for-all string? arguments))
    (assertion-violation 'server/client:run "not a list of strings" arguments))
  (guard (e [(%usage? e) (%say (string-append (condition-message e) "\n")) 2])
    (let ([request (%parse arguments)])
      (cond
        [(%request-mcp? request) (%serve-mcp request)]
        [(%request-list? request)
         (put-string (current-output-port) (%list-text (%running)))
         0]
        [(%target-path (%request-to request) (%request-wait? request))
         => (lambda (path) (%evaluate-here path request))]
        [else (%say (%no-target-text)) 2]))))

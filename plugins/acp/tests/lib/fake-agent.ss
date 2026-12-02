(define-values (libraries folder) (apply values (command-line-arguments)))

(library-directories
  (map (lambda (id)
         (cons (string-append libraries "/" id "/src") (string-append libraries "/" id "/build/obj/src")))
       '("chez-json-rpc" "chez-json")))

(import (json-rpc framing) (json-rpc) (json))

(load-shared-object "libc.so.6")

(define pid ((foreign-procedure "getpid" () int)))

;; Chez's exit, called from a thread other than the main one, ends only
;; that thread.
(define exit-process (foreign-procedure "_exit" (int) void))

(define own-folder (format "~a/~a" folder pid))

(define (path . parts) (apply string-append folder (map (lambda (p) (string-append "/" p)) parts)))

(define (ensure-folder! f) (unless (file-exists? f) (mkdir f)))

(for-each ensure-folder! (list folder own-folder (path "sessions") (path "gates")))

(define (append-line! file text)
  (call-with-port (open-file-output-port file (file-options no-fail no-truncate append) (buffer-mode block)
                    (native-transcoder))
    (lambda (p) (put-string p text) (newline p))))

(define (file-lines file)
  (if (file-exists? file)
      (call-with-input-file file
        (lambda (p)
          (let loop ([lines '()])
            (let ([line (get-line p)])
              (if (eof-object? line) (reverse lines) (loop (cons line lines)))))))
      '()))

(define lock (make-mutex))
(define changed (make-condition))

(define in (standard-input-port))
(define out (standard-output-port))
(define err (standard-error-port))

(define chunk-pause 0.02)

(define queues-and-steers? (not (getenv "ACP_FAKE_PLAIN")))

;; A gate a new session waits for, so a client can be seen while its
;; session starts.
(define start-gate (getenv "ACP_FAKE_START_GATE"))

(define (pause! seconds)
  (sleep (make-time 'time-duration (exact (round (* (- seconds (floor seconds)) 1e9))) (exact (floor seconds)))))

(define (send! message)
  (with-mutex lock
    (put-bytevector out (body->line (json-rpc-message->bytevector message)))
    (flush-output-port out)))

(define (ref object key)
  (let ([pair (and (pair? object) (assoc key object))])
    (and pair (not (eq? (cdr pair) 'null)) (cdr pair))))

(define (update! id update)
  (send! (make-json-rpc-notification "session/update" (list (cons "sessionId" id) (cons "update" update)))))

(define-record-type session
  (fields id cwd (mutable child) (mutable mode) (mutable model) (mutable live?) (mutable turn)))

(define-record-type turn
  (fields (mutable prompts) (mutable steers) (mutable cancelled?) (mutable message)))

(define sessions (make-hashtable string-hash string=?))

(define answers (make-hashtable equal-hash equal?))

(define counter 0)

(define cursors? #f)

(define (next!)
  (with-mutex lock (set! counter (+ counter 1)) counter))

(define (history-file id) (path "sessions" (string-append id ".jsonl")))

(define (meta-file id) (path "sessions" (string-append id ".meta")))

(define (history! s update)
  (append-line! (history-file (session-id s)) (json->string update)))

;; Every session runs a child in the agent's process group, as Claude's
;; adapter runs one claude for each session; its output goes elsewhere, or
;; it would hold the agent's output open after the agent ends.
(define (start-child! s)
  (let ([file (path (number->string pid) "child")])
    (system (format "sleep 600 </dev/null >/dev/null 2>&1 & echo $! > '~a'" file))
    (let ([child (car (file-lines file))])
      (append-line! (path (number->string pid) "children") (string-append (session-id s) " " child))
      (session-child-set! s child))))

(define modes
  '#((("id" . "default") ("name" . "Manual") ("description" . "Always ask"))
     (("id" . "plan") ("name" . "Plan") ("description" . "Plan first"))
     (("id" . "auto") ("name" . "Auto"))))

(define (config-options s)
  (vector
    (list '("id" . "model") '("name" . "Model") '("category" . "model") '("type" . "select")
          (cons "currentValue" (session-model s))
          (cons "options" '#((("value" . "default") ("name" . "Default")) (("value" . "haiku") ("name" . "Haiku 5.5") ("description" . "Fastest")))))
    (list '("id" . "mode") '("name" . "Mode") '("category" . "mode") '("type" . "select")
          (cons "currentValue" (session-mode s))
          (cons "options" '#((("value" . "default") ("name" . "Manual")) (("value" . "plan") ("name" . "Plan")) (("value" . "auto") ("name" . "Auto")))))
    (list '("id" . "notes") '("name" . "Notes") '("type" . "text") '("currentValue" . ""))))

(define (setup-result s)
  (list (cons "sessionId" (session-id s))
        (cons "modes" (list (cons "currentModeId" (session-mode s)) (cons "availableModes" modes)))
        (cons "configOptions" (config-options s))))

(define (apply-config! s options)
  (when (vector? options)
    (vector-for-each
      (lambda (o)
        (let ([id (ref o "configId")] [value (ref o "value")])
          (cond
            [(equal? id "model") (session-model-set! s value)]
            [(equal? id "mode") (session-mode-set! s value)])))
      options)))

(define (new-session! cwd)
  (let* ([id (format "session-~a-~a" pid (next!))] [s (make-session id cwd #f "default" "default" #t #f)])
    (hashtable-set! sessions id s)
    (call-with-output-file (meta-file id) (lambda (p) (write (list cwd #f) p)) 'replace)
    (call-with-output-file (history-file id) (lambda (p) (void)) 'replace)
    (start-child! s)
    s))

(define (commands-update! s)
  (update! (session-id s)
    '(("sessionUpdate" . "available_commands_update")
      ("availableCommands" . #((("name" . "compact") ("description" . "Compact the session") ("input" . null))
                               (("name" . "review") ("description" . "Review the changes")))))))

(define (cursor! s message-id anchor)
  (when cursors?
    (update! (session-id s)
      (list '("sessionUpdate" . "cursor_update") (cons "cursorId" (string-append "before:" message-id))
            '("capabilities" . (("fork" . ()))) (cons "anchor" anchor)))))

(define (user-line? update) (equal? (ref update "sessionUpdate") "user_message_chunk"))

;; As Claude's adapter, a cursor comes with each of your messages that
;; follows another entry: in a replay after the message, anchored to it;
;; live after the last entity the client was told of, since a live prompt
;; is not echoed.
(define (replay! s)
  (let loop ([updates (map string->json (file-lines (history-file (session-id s))))] [first? #t])
    (unless (null? updates)
      (let ([update (car updates)])
        (update! (session-id s) update)
        (when (and (user-line? update) (not first?))
          (cursor! s (ref update "messageId")
            (list '("type" . "user_message") (cons "messageId" (ref update "messageId")) '("position" . "before"))))
        (loop (cdr updates) #f)))))

(define (last-entity s)
  (let ([update (find (lambda (u) (member (ref u "sessionUpdate") '("agent_message_chunk" "agent_thought_chunk" "tool_call")))
                      (reverse (map string->json (file-lines (history-file (session-id s))))))])
    (and update
         (let ([kind (ref update "sessionUpdate")])
           (if (equal? kind "tool_call")
               (list '("type" . "tool_call") (cons "toolCallId" (ref update "toolCallId")) '("position" . "after"))
               (list (cons "type" (if (equal? kind "agent_message_chunk") "agent_message" "agent_thought"))
                     (cons "messageId" (ref update "messageId")) '("position" . "after")))))))

(define (updated-at file)
  (let ([d (time-utc->date (file-modification-time file) 0)])
    (format "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d.000Z" (date-year d) (date-month d) (date-day d) (date-hour d)
            (date-minute d) (date-second d))))

(define (title-of id)
  (let ([meta (call-with-input-file (meta-file id) read)])
    (cadr meta)))

(define (set-title! s title)
  (call-with-output-file (meta-file (session-id s)) (lambda (p) (write (list (session-cwd s) title) p)) 'replace))

;; Message chunks reach the history once their message is whole, as Claude
;; Code writes a message to its session only when it ends, so a load while
;; a reply streams replays none of it.
(define (flush-message! s t)
  (let ([m (turn-message t)])
    (when m
      (turn-message-set! t #f)
      (for-each
        (lambda (run)
          (history! s (list (cons "sessionUpdate" (car run))
                            (cons "content" (list '("type" . "text") (cons "text" (apply string-append (reverse (cdr run))))))
                            (cons "messageId" (car m)))))
        (reverse (cdr m))))))

(define (chunk! s t kind message-id piece)
  (let ([m (turn-message t)])
    (unless (and m (equal? (car m) message-id))
      (flush-message! s t)
      (turn-message-set! t (list message-id)))
    (let ([m (turn-message t)])
      (if (and (pair? (cdr m)) (equal? (car (cadr m)) kind))
          (set-car! (cdr m) (cons kind (cons piece (cdr (cadr m)))))
          (set-cdr! m (cons (list kind piece) (cdr m))))))
  (update! (session-id s)
    (list (cons "sessionUpdate" kind) (cons "content" (list '("type" . "text") (cons "text" piece)))
          (cons "messageId" message-id))))

(define (tool-update! s t update)
  (flush-message! s t)
  (history! s update)
  (update! (session-id s) update))

(define (stopped? t) (with-mutex lock (or (turn-cancelled? t) (pair? (turn-steers t)))))

(define (ask! s t id)
  (let ([request-id (format "permission-~a" (next!))])
    (send! (make-json-rpc-request request-id "session/request_permission"
             (list (cons "sessionId" (session-id s))
                   (cons "toolCall" (list (cons "toolCallId" id) '("title" . "Edit notes.txt") '("kind" . "edit")
                                          '("status" . "pending")
                                          (cons "content" (vector '(("type" . "diff") ("path" . "/tmp/notes.txt")
                                                                    ("oldText" . "apple") ("newText" . "pear"))))))
                   (cons "options" '#((("optionId" . "allow-once") ("name" . "Yes") ("kind" . "allow_once"))
                                      (("optionId" . "allow-always") ("name" . "Always") ("kind" . "allow_always"))
                                      (("optionId" . "reject") ("name" . "No") ("kind" . "reject_once")))))))
    (let ([answer (with-mutex lock
                    (let wait ()
                      (cond
                        [(hashtable-ref answers request-id #f)]
                        [else (condition-wait changed lock) (wait)])))])
      (let* ([outcome (ref (json-rpc-response-result answer) "outcome")]
             [chosen (if (equal? (ref outcome "outcome") "selected") (ref outcome "optionId") "cancelled")])
        (append-line! (path (number->string pid) "answers") (string-append id " " chosen))
        (tool-update! s t (list '("sessionUpdate" . "tool_call_update") (cons "toolCallId" id)
                                (cons "status" (if (member chosen '("allow-once" "allow-always")) "completed" "failed"))))))))

(define (wait-for-gate! t name)
  (let wait ()
    (unless (or (file-exists? (path "gates" name)) (stopped? t))
      (pause! 0.02)
      (wait))))

(define (run-steps! s t steps)
  (let loop ([steps steps])
    (cond
      [(null? steps) "end_turn"]
      [(with-mutex lock (turn-cancelled? t)) "cancelled"]
      [(with-mutex lock (and (pair? (turn-steers t)) (let ([text (car (turn-steers t))]) (turn-steers-set! t (cdr (turn-steers t))) text)))
       => (lambda (text) (run-steps! s t (script-of text)))]
      [else
       (let ([step (car steps)])
         (case (car step)
           [(say think)
            (let ([kind (if (eq? (car step) 'say) "agent_message_chunk" "agent_thought_chunk")])
              (for-each (lambda (piece) (unless (stopped? t) (chunk! s t kind (cadr step) piece) (pause! chunk-pause)))
                        (cddr step)))
            (loop (cdr steps))]
           [(tool)
            (tool-update! s t (list '("sessionUpdate" . "tool_call") (cons "toolCallId" (cadr step)) (cons "title" (caddr step))
                                    (cons "kind" (cadddr step)) '("status" . "pending") '("rawInput" . ()) '("content" . #())
                                    '("locations" . #())))
            (loop (cdr steps))]
           [(edit)
            (let-values ([(id title path line old new) (apply values (cdr step))])
              (tool-update! s t (list '("sessionUpdate" . "tool_call") (cons "toolCallId" id) (cons "title" title) '("kind" . "edit")
                                      '("status" . "pending") (cons "rawInput" (list (cons "file_path" path)))
                                      (cons "content" (vector (list '("type" . "diff") (cons "path" path) (cons "oldText" old) (cons "newText" new))))
                                      (cons "locations" (vector (list (cons "path" path) (cons "line" line)))))))
            (loop (cdr steps))]
           [(output)
            (tool-update! s t (list '("sessionUpdate" . "tool_call_update") (cons "toolCallId" (cadr step))
                                    (cons "content" (vector (list '("type" . "content") (cons "content" (list '("type" . "text") (cons "text" (caddr step)))))))))
            (loop (cdr steps))]
           [(write)
            (call-with-output-file (cadr step) (lambda (p) (put-string p (caddr step))) 'replace)
            (loop (cdr steps))]
           [(running done failed)
            (tool-update! s t (list '("sessionUpdate" . "tool_call_update") (cons "toolCallId" (cadr step))
                                    (cons "status" (case (car step) [(running) "in_progress"] [(done) "completed"] [else "failed"]))))
            (loop (cdr steps))]
           [(ask) (ask! s t (cadr step)) (loop (cdr steps))]
           [(gate) (wait-for-gate! t (cadr step)) (loop (cdr steps))]
           [(pause) (pause! (cadr step)) (loop (cdr steps))]
           [(plan)
            (update! (session-id s)
              (list '("sessionUpdate" . "plan")
                    (cons "entries" (list->vector (map (lambda (e) (list (cons "content" (car e)) '("priority" . "medium") (cons "status" (cadr e))))
                                                       (cdr step))))))
            (loop (cdr steps))]
           [(usage)
            (update! (session-id s)
              (append (list '("sessionUpdate" . "usage_update") (cons "used" (cadr step)) (cons "size" (caddr step)))
                      (if (pair? (cdddr step)) (list (cons "cost" (list (cons "amount" (cadddr step)) '("currency" . "USD")))) '())))
            (loop (cdr steps))]
           [(title)
            (set-title! s (cadr step))
            (update! (session-id s) (list '("sessionUpdate" . "session_info_update") (cons "title" (cadr step))))
            (loop (cdr steps))]
           [(mode)
            (session-mode-set! s (cadr step))
            (update! (session-id s) (list '("sessionUpdate" . "current_mode_update") (cons "currentModeId" (cadr step))))
            (loop (cdr steps))]
           [(login)
            (send! (make-json-rpc-notification "auth/status_update" (list (cons "state" (cadr step)))))
            (loop (cdr steps))]
           [(unknown)
            (update! (session-id s) '(("sessionUpdate" . "prompt_suggestions_update") ("suggestions" . #("next"))))
            (loop (cdr steps))]
           [(stop) (cadr step)]
           [(fail) (list 'error (cadr step) (caddr step))]
           [(exit)
            (put-bytevector err (string->utf8 (caddr step)))
            (flush-output-port err)
            (exit-process (cadr step))]
           [else (loop (cdr steps))]))])))

(define (script-of text)
  (let ([forms (and (> (string-length text) 0) (char=? (string-ref text 0) #\()
                    (guard (c [#t #f])
                      (let ([p (open-input-string text)])
                        (let loop ([forms '()])
                          (let ([form (read p)])
                            (if (eof-object? form) (reverse forms) (loop (cons form forms))))))))])
    (or forms (list (list 'say (format "echo-~a" (next!)) "Echo: " text)))))

(define (answer-prompt! id ending)
  (send!
    (if (pair? ending)
        (make-json-rpc-error-response id (make-json-rpc-error (cadr ending) (caddr ending)))
        (make-json-rpc-response id (list (cons "stopReason" ending))))))

(define (take-in! s prompt)
  (let ([anchor (last-entity s)] [message-id (format "user-~a" (next!))])
    (history! s (list '("sessionUpdate" . "user_message_chunk")
                      (cons "content" (list '("type" . "text") (cons "text" (cdr prompt))))
                      (cons "messageId" message-id)))
    (when anchor (cursor! s message-id anchor))))

;; As Claude's adapter, a prompt sent while a turn runs is taken in, and
;; given its cursor, before the prompt ahead of it is answered.
(define (run-turn! s t)
  (take-in! s (with-mutex lock (car (turn-prompts t))))
  (let loop ()
    (let* ([prompt (with-mutex lock (car (turn-prompts t)))] [ending (run-steps! s t (script-of (cdr prompt)))])
      (flush-message! s t)
      (let ([cancelled (with-mutex lock
                         (cond
                           [(turn-cancelled? t)
                            (let ([all (turn-prompts t)]) (turn-prompts-set! t '()) (session-turn-set! s #f) all)]
                           [else #f]))])
        (cond
          [cancelled (for-each (lambda (p) (answer-prompt! (car p) "cancelled")) cancelled)]
          [else
           (let ([next (with-mutex lock
                         (turn-prompts-set! t (cdr (turn-prompts t)))
                         (if (pair? (turn-prompts t)) (car (turn-prompts t)) (begin (session-turn-set! s #f) #f)))])
             (when next (take-in! s next))
             (answer-prompt! (car prompt) ending)
             (when next (loop)))])))))

(define (session-of params) (hashtable-ref sessions (ref params "sessionId") #f))

(define (answer! id result) (send! (make-json-rpc-response id result)))

(define (refuse! id code message) (send! (make-json-rpc-error-response id (make-json-rpc-error code message))))

(define (request! m)
  (let ([id (json-rpc-request-id m)] [params (json-rpc-request-params m)] [method (json-rpc-request-method m)])
    (cond
      [(string=? method "initialize")
       (let ([session (ref (ref params "clientCapabilities") "session")])
         (set! cursors? (and (pair? session) (assoc "cursors" session) #t)))
       (answer! id
         (list '("protocolVersion" . 1)
               (cons "agentCapabilities"
                 (cons* '("loadSession" . #t) '("sessionCapabilities" . (("close" . ()) ("fork" . ()) ("list" . ())))
                        (if queues-and-steers? '(("_meta" . (("claudeCode" . (("promptQueueing" . #t)))))) '())))
               '("authMethods" . #((("id" . "fake-login") ("name" . "Log in") ("description" . "Run 'fake /login' in the terminal"))))
               '("agentInfo" . (("name" . "fake-agent") ("version" . "1")))
               (cons "_meta" (if queues-and-steers? '(("steering" . (("supported" . #t)))) '()))))
       (send! (make-json-rpc-notification "auth/status_update"
                (list (cons "state" (or (getenv "ACP_FAKE_LOGIN") "authenticated")))))]
      [(string=? method "session/new")
       (when start-gate
         (let wait ()
           (unless (file-exists? (path "gates" start-gate))
             (pause! 0.02)
             (wait))))
       (let ([s (new-session! (ref params "cwd"))])
         (apply-config! s (ref params "configOptions"))
         (answer! id (setup-result s))
         (commands-update! s))]
      [(string=? method "session/load")
       (let* ([sid (ref params "sessionId")]
              [s (or (hashtable-ref sessions sid #f)
                     (and (file-exists? (history-file sid))
                          (let ([s (make-session sid (ref params "cwd") #f "default" "default" #f #f)])
                            (hashtable-set! sessions sid s)
                            s)))])
         (cond
           [(not s) (refuse! id -32002 "no such session")]
           [else
            (unless (session-live? s)
              (session-live?-set! s #t)
              (start-child! s))
            (apply-config! s (ref params "configOptions"))
            (replay! s)
            (answer! id (setup-result s))
            (commands-update! s)]))]
      [(string=? method "session/prompt")
       (let ([s (session-of params)]
             [text (apply string-append
                     (map (lambda (block) (or (ref block "text") "")) (vector->list (ref params "prompt"))))])
         (cond
           [(not s) (refuse! id -32002 "no such session")]
           [else
            (let ([t (with-mutex lock
                       (cond
                         [(session-turn s)
                          (turn-prompts-set! (session-turn s) (append (turn-prompts (session-turn s)) (list (cons id text))))
                          #f]
                         [else
                          (let ([t (make-turn (list (cons id text)) '() #f #f)])
                            (session-turn-set! s t)
                            t)]))])
              (when t (fork-thread (lambda () (run-turn! s t)))))]))]
      [(string=? method "_session/steering")
       (let* ([s (session-of params)]
              [text (apply string-append (map (lambda (block) (or (ref block "text") "")) (vector->list (ref params "prompt"))))]
              [first (car (script-of text))])
         (if (eq? (car first) 'fail)
             (refuse! id (cadr first) (caddr first))
             (let ([injected? (with-mutex lock
                                (let ([t (session-turn s)])
                                  (and t (begin (turn-steers-set! t (append (turn-steers t) (list text))) #t))))])
               (answer! id (if injected? '(("outcome" . "injected")) '(("outcome" . "promptRequired") ("reason" . "noRunningTurn")))))))]
      [(string=? method "session/set_mode")
       (let ([s (session-of params)])
         (session-mode-set! s (ref params "modeId"))
         (answer! id '()))]
      [(string=? method "session/set_config_option")
       (let ([s (session-of params)])
         (apply-config! s (vector params))
         (answer! id (list (cons "configOptions" (config-options s)))))]
      [(string=? method "session/close")
       (let ([s (session-of params)])
         (when (and s (session-child s))
           (system (format "kill ~a" (session-child s)))
           (session-child-set! s #f)
           (session-live?-set! s #f))
         (answer! id '()))]
      [(string=? method "session/fork")
       (let* ([from (session-of params)] [lines (file-lines (history-file (session-id from)))] [cursor (ref params "cursorId")]
              [before (and cursor
                           (let loop ([lines lines] [kept '()])
                             (cond
                               [(null? lines) #f]
                               [(let ([update (string->json (car lines))])
                                  (and (user-line? update) (equal? cursor (string-append "before:" (ref update "messageId")))))
                                (reverse kept)]
                               [else (loop (cdr lines) (cons (car lines) kept))])))])
         (if (and cursor (not before))
             (refuse! id -32602 "no such cursor")
             (let ([s (new-session! (ref params "cwd"))])
               (for-each (lambda (line) (append-line! (history-file (session-id s)) line)) (or before lines))
               (answer! id (setup-result s)))))]
      [(string=? method "session/list")
       (let ([cwd (ref params "cwd")])
         (answer! id
           (list (cons "sessions"
                       (list->vector
                         (filter values
                           (map (lambda (file)
                                  (let* ([n (string-length file)]
                                         [id (and (> n 5) (string=? (substring file (- n 5) n) ".meta") (substring file 0 (- n 5)))]
                                         [meta (and id (call-with-input-file (meta-file id) read))])
                                    (and meta (equal? (car meta) cwd)
                                         (list (cons "sessionId" id) (cons "cwd" cwd) (cons "title" (or (cadr meta) 'null))
                                               (cons "updatedAt" (updated-at (meta-file id)))))))
                                (sort string>? (directory-list (path "sessions"))))))))))]
      [else (refuse! id json-rpc-method-not-found-code "no such method")])))

(define (notified! m)
  (when (string=? (json-rpc-notification-method m) "session/cancel")
    (let ([s (session-of (json-rpc-notification-params m))])
      (with-mutex lock
        (when (and s (session-turn s))
          (turn-cancelled?-set! (session-turn s) #t))
        (condition-broadcast changed)))))

(append-line! (path "started") (number->string pid))

(let loop ()
  (let ([body (read-line-frame in)])
    (unless (eof-object? body)
      (append-line! (path (number->string pid) "received") (utf8->string body))
      (let ([m (bytevector->json-rpc-message body)])
        (cond
          [(json-rpc-request? m) (request! m)]
          [(json-rpc-notification? m) (notified! m)]
          [else
           (with-mutex lock
             (hashtable-set! answers (json-rpc-response-id m) m)
             (condition-broadcast changed))]))
      (loop))))

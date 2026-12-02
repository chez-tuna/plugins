#!tuna
(import (jsonrpc) (processes) (downloads) (json-rpc) (hooks) (tables) (saved))

(define %self (current-owner))

(define-enumeration login (unknown logged-in logged-out) %logins)

(define-enumeration activity (starting idle working waiting exited) %activities)

(define-enumeration stop (end-turn max-tokens max-turn-requests refusal cancelled error) %stops)

(define-enumeration plan-status (pending in-progress completed) %plan-statuses)

(define-enumeration tool-kind (read edit delete move search execute think fetch switch-mode other) %tool-kinds)

(define-enumeration tool-status (pending running done failed) %tool-statuses)

(define-enumeration permission-kind (allow-once allow-always reject-once reject-always) %permission-kinds)

(define-condition-type &refused &error %make-refused refused?)

(hooks:define-hook session-changed
  "Called with a session whenever the agent's messages change it, when it starts or ends, and when its agent's login changes.")

(hooks:define-hook activity-changed "Called with a session, its old activity and its new one.")

(hooks:define-hook tool-call-ended
  "Called with a session and a tool call when a call the session saw pending or running becomes done or failed, not for a loaded session's replay.")

(hooks:define-hook prompt-refused "Called with a session and the text of a prompt the agent answered with an error.")

(hooks:define-hook permission-responders
  "Called with a session and a permission before the permission waits, in order of depth, until an entry returns one of the permission's options, which answers it; an entry returns #f to pass.")

(tables:define-table agents "Maps an agent's name to its description, made with acp:agent.")

(define-record-type (%agent %make-agent agent?)
  (sealed #t)
  (fields title command environment config-options session-meta download))

(define (%config-options? v)
  (and (list? v) (for-all (lambda (pair) (and (pair? pair) (string? (car pair)) (string? (cdr pair)))) v)))

(define (%check-and-make-agent title command environment config-options session-meta download)
  (define who 'acp:agent)
  (unless (string? title)
    (assertion-violation who "not a string" title))
  (unless (and (list? command) (pair? command) (for-all string? command))
    (assertion-violation who "not a list of a program and its arguments" command))
  (unless (processes:environment? environment)
    (assertion-violation who "not an association list of variable names and values" environment))
  (unless (%config-options? config-options)
    (assertion-violation who "not an association list of configuration option ids and values" config-options))
  (unless (or (not download) (equal? (car command) (downloads:artifact-program download)))
    (assertion-violation who "the command's program is not the artifact's program" command download))
  (%make-agent title command environment config-options session-meta download))

(define-syntax agent
  (lambda (x)
    (define names '(environment config-options session-meta download))
    (syntax-case x ()
      [(_ title command [name value] ...)
       (for-all identifier? #'(name ...))
       (let loop ([given #'(name ...)] [seen '()])
         (cond
           [(pair? given)
            (let ([n (syntax->datum (car given))])
              (unless (memq n names)
                (syntax-violation 'acp:agent "unknown clause" x (car given)))
              (when (memq n seen)
                (syntax-violation 'acp:agent "clause given twice" x (car given)))
              (loop (cdr given) (cons n seen)))]
           [else
            (with-syntax ([(argument ...)
                           (let ([pairs (map cons (syntax->datum #'(name ...)) #'(value ...))])
                             (map (lambda (n)
                                    (cond
                                      [(assq n pairs) => cdr]
                                      [(memq n '(session-meta download)) #'#f]
                                      [else #''()]))
                                  names))])
              #'(%check-and-make-agent title command argument ...))]))]
      [_ (syntax-violation 'acp:agent "expected (acp:agent title-expr command-expr [clause expr] ...)" x)])))

(define (%exported-name id)
  (let ([owner (current-owner)])
    (if (member owner '((init) (repl)))
        id
        (string->symbol (format "~{~a~^/~}:~a" owner id)))))

(define (%define-agent! id description)
  (let ([name (%exported-name id)])
    (tables:set! agents name description)
    name))

(define-syntax define-agent
  (lambda (x)
    (syntax-case x ()
      [(_ id title command clause ...)
       (identifier? #'id)
       #'(define-public id (%define-agent! 'id (agent title command clause ...)))]
      [_ (syntax-violation 'acp:define-agent "expected (acp:define-agent id title-expr command-expr clause ...)" x)])))

(define (claude-session-meta)
  '(("claudeCode" . (("options" . (("thinking" . (("type" . "adaptive") ("display" . "summarized")))))))))

(downloads:define-artifact claude-adapter "Claude's ACP adapter and Claude Code" "0.114.0"
  [program "claude-agent-acp"]
  [linux-x86_64
   (downloads:archive "https://github.com/agentclientprotocol/claude-agent-acp/releases/download/v0.114.0/claude-agent-acp-linux-x64.tar.gz"
     "330fdfdccb85218f0d301589cb0743a40685578092b7fc67e21601bc6a017ad1" 240819985 526949096 "claude-agent-acp")]
  [linux-aarch64
   (downloads:archive "https://github.com/agentclientprotocol/claude-agent-acp/releases/download/v0.114.0/claude-agent-acp-linux-arm64.tar.gz"
     "bca4bd38c506ee625bb9b596c97cd943618ea242df36bd8d4a781b9c610379a0" 237010408 509850184 "claude-agent-acp")])

(define-agent claude "Claude" '("claude-agent-acp") [session-meta (claude-session-meta)] [download claude-adapter])

(define-record-type (%mode %make-mode mode?)
  (sealed #t)
  (fields (immutable id mode-id) (immutable name mode-name) (immutable description mode-description)))

(define-record-type (%config-option %make-config-option config-option?)
  (sealed #t)
  (fields (immutable id config-option-id) (immutable name config-option-name) (immutable category %config-option-category)
          (immutable value config-option-value) (immutable choices config-option-choices)))

(define-record-type (%config-choice %make-config-choice config-choice?)
  (sealed #t)
  (fields (immutable value config-choice-value) (immutable name config-choice-name)
          (immutable description config-choice-description)))

(define-record-type (%slash-command %make-slash-command slash-command?)
  (sealed #t)
  (fields (immutable name slash-command-name) (immutable description slash-command-description)))

(define-record-type (%plan-entry %make-plan-entry plan-entry?)
  (sealed #t)
  (fields (immutable text plan-entry-text) (immutable status plan-entry-status)))

(define-record-type (%usage %make-usage usage?)
  (sealed #t)
  (fields (immutable used usage-used) (immutable size usage-size) (immutable cost usage-cost)))

(define-record-type (%saved-session %make-saved-session saved-session?)
  (sealed #t)
  (fields (immutable id saved-session-id) (immutable title saved-session-title)
          (immutable updated saved-session-updated)))

(define-record-type (%item %make-item %item?)
  (fields (immutable key item-key)))

(define-record-type (%user-message %make-user-message user-message?)
  (parent %item) (sealed #t)
  (fields (immutable text user-message-text)))

(define-record-type (%reply %make-reply reply?)
  (parent %item) (sealed #t)
  (fields (immutable text reply-text)))

(define-record-type (%thought %make-thought thought?)
  (parent %item) (sealed #t)
  (fields (immutable text thought-text)))

(define-record-type (%tool-call %make-tool-call tool-call?)
  (parent %item) (sealed #t)
  (fields (immutable id tool-call-id) (immutable title tool-call-title) (immutable kind tool-call-kind)
          (immutable status tool-call-status) (immutable input tool-call-input) (immutable content tool-call-content)
          (immutable locations tool-call-locations)))

(define-record-type (%notice %make-notice notice?)
  (parent %item) (sealed #t)
  (fields (immutable level notice-level) (immutable text notice-text)))

(define-record-type (%diff %make-diff diff?)
  (sealed #t)
  (fields (immutable path diff-path) (immutable old-text diff-old-text) (immutable new-text diff-new-text)))

(define-record-type (%permission %make-permission permission?)
  (sealed #t)
  (fields (immutable id permission-id) (immutable tool-call permission-tool-call)
          (immutable options permission-options) (mutable resume %permission-resume %permission-resume-set!)))

(define-record-type (%permission-option %make-permission-option permission-option?)
  (sealed #t)
  (fields (immutable id %permission-option-id) (immutable name permission-option-name)
          (immutable kind permission-option-kind)))

(module %internals
  (make-link link? link-agent link-connection link-connection-set! link-ready? link-ready?-set!
   link-takes-prompts? link-takes-prompts?-set! link-steers? link-steers?-set! link-can-close? link-can-close?-set!
   link-can-fork? link-can-fork?-set! link-login-text link-login-text-set!
   link-waiters link-waiters-set! link-holds link-holds-set! link-stopped? link-stopped?-set! link-ran link-ran-set!
   make-session session-record? %session-agent %session-directory %session-id %session-id-set!
   %session-title %session-title-set! %session-activity %session-activity-set!
   %session-last-stop %session-last-stop-set! %session-link %session-link-set!
   %session-set-up? %session-set-up?-set! %session-exited? %session-exited?-set!
   %session-modes %session-modes-set! %session-mode %session-mode-set!
   %session-options %session-options-set! %session-commands %session-commands-set! %session-plan %session-plan-set!
   %session-usage %session-usage-set! %session-user-config %session-user-config-set!
   %session-prompts %session-prompts-set! %session-follow-ups %session-follow-ups-set!
   %session-permissions %session-permissions-set! %session-entries %session-entries-set! %session-keys
   %session-pass %session-pass-set! %session-loading? %session-loading?-set! %session-cache %session-cache-set!
   %session-waiters %session-waiters-set! %session-cancelling? %session-cancelling?-set!
   %session-cursors %session-pending-cursors %session-pending-cursors-set! %session-steered
   make-prompt prompt-text
   make-entry entry-kind entry-key entry-pieces entry-pieces-set! entry-item entry-item-set!
   make-pass pass-last pass-last-set! pass-counters
   ref)

  (define-record-type (link make-link link?)
    (sealed #t)
    (fields agent (mutable connection) (mutable ready?) (mutable takes-prompts?) (mutable steers?)
            (mutable can-close?) (mutable can-fork?) (mutable login-text) (mutable waiters) (mutable holds)
            (mutable stopped?) (mutable ran))
    (protocol
      (lambda (new)
        (lambda (agent)
          (new agent #f #f #f #f #f #f #f '() 0 #f #f)))))

  (define-record-type (%session make-session session-record?)
    (sealed #t)
    (fields agent directory
            (mutable id) (mutable title) (mutable activity) (mutable last-stop) (mutable link)
            (mutable set-up?) (mutable exited?)
            (mutable modes) (mutable mode) (mutable options) (mutable commands) (mutable plan) (mutable usage)
            (mutable user-config) (mutable prompts) (mutable follow-ups) (mutable permissions)
            (mutable entries) keys (mutable pass) (mutable loading?) (mutable cache) (mutable waiters)
            (mutable cancelling?) cursors (mutable pending-cursors) steered)
    (protocol
      (lambda (new)
        (lambda (agent directory id)
          (new agent directory id #f (activity starting) #f #f #f #f '() #f '() '() '() #f '() '() '() '()
               '() (make-hashtable equal-hash equal?) (make-pass) #f #f '() #f (make-hashtable equal-hash equal?) '()
               (make-hashtable equal-hash equal?))))))

  ;; An answer finds its prompt by eq?, since two prompts may hold one
  ;; text.
  (define-record-type (prompt make-prompt prompt?)
    (sealed #t)
    (fields text))

  ;; A reply's or thought's pieces are kept newest first and joined when
  ;; its item is made, since joining them at each chunk would copy the
  ;; reply each time.
  (define-record-type (entry make-entry entry?)
    (sealed #t)
    (fields kind key (mutable pieces) (mutable item)))

  (define-record-type (pass make-pass pass?)
    (sealed #t)
    (fields (mutable last) counters)
    (protocol (lambda (new) (lambda () (new #f (make-hashtable equal-hash equal?))))))

  (define (ref object key)
    (let ([pair (and (pair? object) (assoc key object))])
      (and pair (not (eq? (cdr pair) 'null)) (cdr pair)))))

(import %internals)

(define %links '())

(define %sessions '())

(define %agent-logins (make-eq-hashtable))

(saved:define-saved %saved-sessions '() (lambda (v) (and (list? v) (for-all vector? v))))

;; Kept apart from the open sessions, since a session loaded again after
;; it closed must start with the options set in it.
(saved:define-saved %chosen-options '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (e)
                    (and (vector? e) (fx= (vector-length e) 3) (symbol? (vector-ref e 0)) (string? (vector-ref e 1))
                         (%config-options? (vector-ref e 2))))
                  v))))

(define (%check-session who v)
  (unless (session-record? v)
    (assertion-violation who "not a session" v)))

(define (%check-agent-name who v)
  (unless (and (symbol? v) (tables:ref agents v #f))
    (assertion-violation who "not an agent of acp:agents" v)))

(define (%check-directory who v)
  (unless (and (string? v) (fx> (string-length v) 0) (char=? (string-ref v 0) #\/))
    (assertion-violation who "not an absolute path" v)))

(define (%refusal who message)
  (condition (%make-refused) (make-who-condition who) (make-message-condition message)))

(define (%refuse who message) (raise (%refusal who message)))

(define (%title-of agent-name)
  (let ([a (tables:ref agents agent-name #f)])
    (if a (%agent-title a) (symbol->string agent-name))))

(define (%title s) (%title-of (%session-agent s)))

(define (agent-title agent-name)
  (%check-agent-name 'acp:agent-title agent-name)
  (%title-of agent-name))

(define (agent-command agent-name)
  (%check-agent-name 'acp:agent-command agent-name)
  (%agent-command (tables:ref agents agent-name #f)))

(define (%message-of e)
  (cond
    [(not (message-condition? e)) "it gave no reason"]
    [(and (format-condition? e) (irritants-condition? e)) (apply format (condition-message e) (condition-irritants e))]
    [else (condition-message e)]))

(define (%chosen-options-of agent-name id)
  (let ([e (find (lambda (e) (and (eq? (vector-ref e 0) agent-name) (equal? (vector-ref e 1) id))) (%chosen-options))])
    (if e (vector-ref e 2) '())))

(define (%save!)
  (let ([open (filter %session-id %sessions)])
    (saved:set! %saved-sessions
      (map (lambda (s) (vector (%session-agent s) (%session-directory s) (%session-id s))) open))
    (saved:set! %chosen-options
      (append
        (map (lambda (s) (vector (%session-agent s) (%session-id s) (%session-user-config s)))
             (filter (lambda (s) (pair? (%session-user-config s))) open))
        (remp (lambda (e)
                (exists (lambda (s) (and (eq? (%session-agent s) (vector-ref e 0)) (equal? (%session-id s) (vector-ref e 1)))) open))
              (%chosen-options))))))

(define (%entry-text e) (apply string-append (reverse (entry-pieces e))))

(define (%entry-item e)
  (or (entry-item e)
      (let ([item (case (entry-kind e)
                    [(user) (%make-user-message (entry-key e) (%entry-text e))]
                    [(reply) (%make-reply (entry-key e) (%entry-text e))]
                    [else (%make-thought (entry-key e) (%entry-text e))])])
        (entry-item-set! e item)
        item)))

(define (%transcript s)
  (or (%session-cache s)
      (let ([items (reverse (map %entry-item (%session-entries s)))])
        (%session-cache-set! s items)
        items)))

(define (%place s) (length (%session-entries s)))

(define (%add-entry! s e)
  (%session-entries-set! s (cons e (%session-entries s)))
  (hashtable-set! (%session-keys s) (entry-key e) e)
  (%session-cache-set! s #f)
  (when (and (eq? (entry-kind e) 'user) (pair? (%session-pending-cursors s)))
    (%place-cursors! s)))

;; A cursor marks the place before one of your messages, where a fork can
;; start. A live prompt is never echoed, so its cursor follows the entity
;; before it instead of naming it, and a text sent while a turn runs shows
;; only once the prompt before it is answered, so the cursor may come
;; first. A turn that reports nothing leaves the next prompt's cursor on
;; the same entity, so the newest of your prompts after it is the one.
(define (%anchor-entry s anchor)
  (let ([type (ref anchor "type")])
    (cond
      [(equal? type "tool_call") (hashtable-ref (%session-keys s) (ref anchor "toolCallId") #f)]
      [(assoc type '(("agent_message" . reply) ("agent_thought" . thought) ("user_message" . user)))
       => (lambda (pair)
            (let ([id (ref anchor "messageId")])
              (find (lambda (e)
                      (let ([key (entry-key e)]) (and (pair? key) (eq? (car key) (cdr pair)) (equal? (cadr key) id))))
                    (%session-entries s))))]
      [else #f])))

(define (%cursor-message s anchor)
  (let ([e (%anchor-entry s anchor)])
    (and e
         (if (equal? (ref anchor "position") "before")
             (and (eq? (entry-kind e) 'user) e)
             (let loop ([entries (%session-entries s)])
               (let ([n (car entries)])
                 (cond
                   [(eq? n e) #f]
                   [(and (eq? (entry-kind n) 'user) (not (hashtable-contains? (%session-cursors s) (entry-key n)))
                         (not (hashtable-contains? (%session-steered s) (entry-key n))))
                    n]
                   [else (loop (cdr entries))])))))))

(define (%place-cursors! s)
  (%session-pending-cursors-set! s
    (reverse
      (fold-left (lambda (waiting pending)
                   (let ([message (%cursor-message s (cdr pending))])
                     (cond
                       [message (hashtable-set! (%session-cursors s) (entry-key message) (car pending)) waiting]
                       [else (cons pending waiting)])))
                 '() (%session-pending-cursors s)))))

(define (%touched! s e)
  (entry-item-set! e #f)
  (%session-cache-set! s #f))

(define (%notice! s level text)
  (let ([key (%place s)])
    (%add-entry! s (make-entry 'notice key '() (%make-notice key level text)))))

;; A steered text gets no cursor, so it is marked before it is added,
;; where a waiting cursor would otherwise take it.
(define (%user-message! s text steered?)
  (let ([key (%place s)])
    (when steered? (hashtable-set! (%session-steered s) key #t))
    (%add-entry! s (make-entry 'user key (list text) #f))
    (pass-last-set! (%session-pass s) #f)))

(define (%clear-transcript! s)
  (%session-entries-set! s '())
  (hashtable-clear! (%session-keys s))
  (hashtable-clear! (%session-cursors s))
  (hashtable-clear! (%session-steered s))
  (%session-pending-cursors-set! s '())
  (%session-pass-set! s (make-pass))
  (%session-cache-set! s #f))

;; A run of one kind of chunk in one message is one item, until another
;; item arrives; its key is its kind, the message's id and its place among
;; that message's runs of its kind, since Claude's thinking and the text
;; after it come in one API message and carry one id. An agent that sends
;; no message id has runs keyed by their place in the transcript.
(define (%run-key s kind message-id)
  (let* ([pass (%session-pass s)] [last (pass-last pass)])
    (cond
      [message-id
       (if (and (pair? last) (eq? (car last) kind) (equal? (cadr last) message-id))
           last
           (let* ([counter (cons kind message-id)] [n (hashtable-ref (pass-counters pass) counter 0)])
             (hashtable-set! (pass-counters pass) counter (fx+ n 1))
             (list kind message-id n)))]
      [(and (fixnum? last) (let ([e (hashtable-ref (%session-keys s) last #f)]) (and e (eq? (entry-kind e) kind)))) last]
      [else (%place s)])))

(define (%chunk! s kind message-id text)
  (let* ([key (%run-key s kind message-id)] [e (hashtable-ref (%session-keys s) key #f)])
    (pass-last-set! (%session-pass s) key)
    (cond
      [e
       (entry-pieces-set! e (cons text (entry-pieces e)))
       (%touched! s e)]
      [else (%add-entry! s (make-entry kind key (list text) #f))])))

(define (%tool-status-of v)
  (cond
    [(equal? v "in_progress") (tool-status running)]
    [(equal? v "completed") (tool-status done)]
    [(equal? v "failed") (tool-status failed)]
    [else (tool-status pending)]))

(define (%tool-kind-of v)
  (cond
    [(and (string? v) (assoc v '(("read" . read) ("edit" . edit) ("delete" . delete) ("move" . move)
                                  ("search" . search) ("execute" . execute) ("think" . think) ("fetch" . fetch)
                                  ("switch_mode" . switch-mode))))
     => cdr]
    [else (tool-kind other)]))

(define (%content-of v)
  (if (vector? v)
      (filter values
        (map (lambda (c)
               (let ([type (ref c "type")])
                 (cond
                   [(equal? type "diff") (%make-diff (or (ref c "path") "") (ref c "oldText") (or (ref c "newText") ""))]
                   [(equal? type "content")
                    (let ([block (ref c "content")]) (and (equal? (ref block "type") "text") (ref block "text")))]
                   [else #f])))
             (vector->list v)))
      '()))

(define (%locations-of v)
  (if (vector? v)
      (map (lambda (l) (cons (or (ref l "path") "") (let ([line (ref l "line")]) (and (fixnum? line) line))))
           (vector->list v))
      '()))

(define (%merged-tool old update)
  (let ([field (lambda (key old-value convert)
                 (let ([pair (assoc key update)])
                   (if (and pair (not (eq? (cdr pair) 'null))) (convert (cdr pair)) old-value)))])
    (%make-tool-call (item-key old) (tool-call-id old)
      (field "title" (tool-call-title old) (lambda (v) (if (string? v) v (tool-call-title old))))
      (field "kind" (tool-call-kind old) %tool-kind-of)
      (field "status" (tool-call-status old) %tool-status-of)
      (field "rawInput" (tool-call-input old) values)
      (field "content" (tool-call-content old) %content-of)
      (field "locations" (tool-call-locations old) %locations-of))))

(define (%new-tool id) (%make-tool-call id id "" (tool-kind other) (tool-status pending) '() '() '()))

(define (%tool! s update)
  (let* ([id (or (ref update "toolCallId") "")] [e (hashtable-ref (%session-keys s) id #f)])
    (cond
      [e
       (let* ([old (entry-item e)] [new (%merged-tool old update)])
         (entry-item-set! e new)
         (%session-cache-set! s #f)
         (when (and (not (%session-loading? s))
                    (memq (tool-call-status old) (list (tool-status pending) (tool-status running)))
                    (memq (tool-call-status new) (list (tool-status done) (tool-status failed))))
           (tool-call-ended s new)))]
      [else
       (%add-entry! s (make-entry 'tool id '() (%merged-tool (%new-tool id) update)))
       (pass-last-set! (%session-pass s) id)])))

(define (%text-of content)
  (let ([type (ref content "type")])
    (cond
      [(equal? type "text") (or (ref content "text") "")]
      [(equal? type "resource_link") (or (ref content "uri") "")]
      [else ""])))

(define (%plan-status-of v)
  (cond
    [(equal? v "in_progress") (plan-status in-progress)]
    [(equal? v "completed") (plan-status completed)]
    [else (plan-status pending)]))

(define (%choices-of v)
  (if (vector? v)
      (apply append
        (map (lambda (c)
               (if (vector? (ref c "options"))
                   (%choices-of (ref c "options"))
                   (let ([value (ref c "value")])
                     (if (string? value)
                         (list (%make-config-choice value (or (ref c "name") value) (ref c "description")))
                         '()))))
             (vector->list v)))
      '()))

(define (%options-of v)
  (if (vector? v)
      (filter values
        (map (lambda (o)
               (and (vector? (ref o "options"))
                    (%make-config-option (or (ref o "id") "") (or (ref o "name") (ref o "id") "") (ref o "category")
                                         (let ([value (ref o "currentValue")]) (if (string? value) value ""))
                                         (%choices-of (ref o "options")))))
             (vector->list v)))
      '()))

(define (%modes-of v)
  (let ([available (and (pair? v) (ref v "availableModes"))])
    (if (vector? available)
        (map (lambda (m) (%make-mode (or (ref m "id") "") (or (ref m "name") (ref m "id") "") (ref m "description")))
             (vector->list available))
        '())))

(define (%mode-named s id)
  (find (lambda (m) (equal? (mode-id m) id)) (%session-modes s)))

(define (%apply-setup! s result)
  (let ([modes (ref result "modes")])
    (when (pair? modes)
      (%session-modes-set! s (%modes-of modes))
      (%session-mode-set! s (%mode-named s (ref modes "currentModeId")))))
  (when (vector? (ref result "configOptions"))
    (%session-options-set! s (%options-of (ref result "configOptions")))))

;; An update of a kind not named here is left alone, as ACP lets an agent
;; send kinds a client asked for, and Claude's adapter sends some unasked.
;; The agent echoes no prompt this plugin sends, so your messages come
;; from it only in a load's replay.
(define (%apply-update! s update)
  (let ([kind (ref update "sessionUpdate")])
    (cond
      [(equal? kind "agent_message_chunk")
       (%chunk! s 'reply (ref update "messageId") (%text-of (ref update "content")))]
      [(equal? kind "agent_thought_chunk")
       (%chunk! s 'thought (ref update "messageId") (%text-of (ref update "content")))]
      [(equal? kind "user_message_chunk")
       (when (%session-loading? s)
         (%chunk! s 'user (ref update "messageId") (%text-of (ref update "content"))))]
      [(or (equal? kind "tool_call") (equal? kind "tool_call_update")) (%tool! s update)]
      [(equal? kind "plan")
       (%session-plan-set! s
         (let ([entries (ref update "entries")])
           (if (vector? entries)
               (map (lambda (e) (%make-plan-entry (or (ref e "content") "") (%plan-status-of (ref e "status"))))
                    (vector->list entries))
               '())))]
      [(equal? kind "usage_update")
       (let ([used (ref update "used")] [size (ref update "size")] [cost (ref update "cost")])
         (when (and (integer? used) (integer? size) (> size 0))
           (%session-usage-set! s (%make-usage used size (let ([amount (and (pair? cost) (ref cost "amount"))])
                                                           (and (real? amount) amount))))))]
      [(equal? kind "cursor_update")
       (let ([id (ref update "cursorId")] [anchor (ref update "anchor")] [capabilities (ref update "capabilities")])
         (when (and (string? id) (pair? anchor) (pair? capabilities) (assoc "fork" capabilities))
           (%session-pending-cursors-set! s (append (%session-pending-cursors s) (list (cons id anchor))))
           (%place-cursors! s)))]
      [(equal? kind "session_info_update")
       (let ([title (ref update "title")])
         (when (string? title) (%session-title-set! s title)))]
      [(equal? kind "current_mode_update")
       (%session-mode-set! s (or (%mode-named s (ref update "currentModeId")) (%session-mode s)))]
      [(equal? kind "config_option_update")
       (when (vector? (ref update "configOptions"))
         (%session-options-set! s (%options-of (ref update "configOptions"))))]
      [(equal? kind "available_commands_update")
       (%session-commands-set! s
         (let ([commands (ref update "availableCommands")])
           (if (vector? commands)
               (map (lambda (c) (%make-slash-command (or (ref c "name") "") (or (ref c "description") "")))
                    (vector->list commands))
               '())))])))

(define (%busy? s) (memq (%session-activity s) (list (activity working) (activity waiting))))

(define (session-working? s)
  (%check-session 'acp:session-working? s)
  (and (%busy? s) #t))

;; An idle session loses nothing at a quit, since it opens again on its
;; session, so a quit asks about the agent only while a turn runs.
(define (%refresh-query! link)
  (when (%link-running? link)
    (processes:set-query-on-exit! (jsonrpc:connection-process (link-connection link))
      (and (exists (lambda (s) (and (eq? (%session-link s) link) (%busy? s))) %sessions) #t))))

(define (%activity-now s)
  (cond
    [(%session-exited? s) (activity exited)]
    [(not (%session-set-up? s)) (activity starting)]
    [(pair? (%session-permissions s)) (activity waiting)]
    [(pair? (%session-prompts s)) (activity working)]
    [else (activity idle)]))

(define (%refresh-activity! s)
  (let ([old (%session-activity s)] [new (%activity-now s)])
    (unless (eq? old new)
      (%session-activity-set! s new)
      (when (%session-link s) (%refresh-query! (%session-link s)))
      (activity-changed s old new))))

(define (%changed! s)
  (%refresh-activity! s)
  (session-changed s))

(define (%wake! s outcome)
  (let ([waiters (%session-waiters s)])
    (%session-waiters-set! s '())
    (for-each (lambda (resume) (resume outcome)) waiters)))

(define (%link-running? link)
  (and link (not (link-stopped? link)) (link-connection link) (jsonrpc:running? (link-connection link)) #t))

;; A link whose program is still being downloaded has no connection yet.
(define (%link-live? link)
  (and link (not (link-stopped? link)) (or (not (link-connection link)) (jsonrpc:running? (link-connection link))) #t))

(define (%running-link agent-name)
  (find (lambda (link) (and (eq? (link-agent link) agent-name) (not (link-stopped? link)))) %links))

(define (%sessions-of link) (filter (lambda (s) (eq? (%session-link s) link)) %sessions))

(define (%session-of-id id) (and (string? id) (find (lambda (s) (equal? (%session-id s) id)) %sessions)))

(define (%handlers link)
  (jsonrpc:handlers
    [request (lambda (c method params) (%agent-request link method params))]
    [notification (lambda (c method params) (%notified link method params))]
    [exit (lambda (c status) (%link-exited! link status))]))

;; As acp, so what an answer's handler changes is acp's, not that of the
;; REPL, whose command sent the request.
(define (%send-async! link method params on-result on-error)
  (call-as-owner %self
    (lambda () (jsonrpc:request-async (link-connection link) method params on-result on-error))))

(define (%start-program! link a program directory)
  (link-connection-set! link
    (call-as-owner %self
      (lambda ()
        (jsonrpc:start (%agent-title a) (cons program (cdr (%agent-command a))) (%handlers link)
          (processes:options [directory directory] [environment (%agent-environment a)])
          (jsonrpc:framing lines)))))
  (%send-async! link "initialize"
    '(("protocolVersion" . 1)
      ("clientCapabilities" . (("fs" . (("readTextFile" . #f) ("writeTextFile" . #f))) ("terminal" . #f)
                               ("session" . (("cursors" . ())))))
      ("clientInfo" . (("name" . "tuna") ("title" . "Tuna") ("version" . "1"))))
    (lambda (result) (%initialized! link result))
    (lambda (e) (unless (jsonrpc:ended? e) (%initialize-refused! link e)))))

;; Asking and downloading pause, so they run in a task of acp's; the
;; sessions may all close meanwhile, which stops the link.
(define (%fetch-and-start! link a directory)
  (let ([program (guard (c [(not (cancelled? c))
                            (%end-link! link (format "~a could not start: ~a" (%agent-title a) (%message-of c)))
                            #f])
                   (downloads:fetch! (%agent-download a)))])
    (when (and program (not (link-stopped? link)))
      (unless (equal? program (processes:program-path (car (%agent-command a))))
        (link-ran-set! link program))
      (%start-program! link a program directory))))

(define (%start-link! agent-name directory)
  (let* ([a (tables:ref agents agent-name #f)] [link (make-link agent-name)])
    (set! %links (cons link %links))
    (if (%agent-download a)
        (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%fetch-and-start! link a directory)))))
        (%start-program! link a (car (%agent-command a)) directory))
    link))

(define (%link-for! agent-name directory)
  (or (%running-link agent-name) (%start-link! agent-name directory)))

(define (%initialized! link result)
  (let* ([capabilities (or (ref result "agentCapabilities") '())]
         [sessions (or (ref capabilities "sessionCapabilities") '())]
         [methods (ref result "authMethods")])
    (link-takes-prompts?-set! link (eq? #t (ref (ref (ref capabilities "_meta") "claudeCode") "promptQueueing")))
    (link-steers?-set! link (eq? #t (ref (ref (ref result "_meta") "steering") "supported")))
    (link-can-close?-set! link (and (assoc "close" sessions) #t))
    (link-can-fork?-set! link (and (assoc "fork" sessions) #t))
    (link-login-text-set! link
      (and (vector? methods) (fx> (vector-length methods) 0)
           (let ([m (vector-ref methods 0)]) (or (ref m "description") (ref m "name")))))
    (link-ready?-set! link #t)
    (let ([waiters (reverse (link-waiters link))])
      (link-waiters-set! link '())
      (for-each (lambda (thunk) (thunk)) waiters))))

(define (%end-link! link text)
  (let ([sessions (%sessions-of link)])
    (%stop-link! link)
    (for-each
      (lambda (s)
        (%exit-session! s)
        (%notice! s 'error text)
        (%changed! s))
      sessions)
    (%release-waiters! link)))

(define (%initialize-refused! link e)
  (%end-link! link (format "~a refused to start: ~a" (%title-of (link-agent link)) (%message-of e))))

;; A link that stops before it is ready still runs its waiters, each of
;; which checks that the link runs, so a task waiting for it is told.
(define (%release-waiters! link)
  (let ([waiters (reverse (link-waiters link))])
    (link-waiters-set! link '())
    (for-each (lambda (thunk) (thunk)) waiters)))

(define (%when-ready! link thunk)
  (if (link-ready? link)
      (thunk)
      (link-waiters-set! link (cons thunk (link-waiters link)))))

(define (%stop-link! link)
  (unless (link-stopped? link)
    (link-stopped?-set! link #t)
    (set! %links (remq link %links))
    (when (link-connection link) (jsonrpc:stop! (link-connection link)))))

(define (%maybe-stop-link! link)
  (when (and (null? (%sessions-of link)) (fx= (link-holds link) 0))
    (%stop-link! link)))

(define (%last-lines text n)
  (let* ([end (let loop ([end (string-length text)])
                (if (and (fx> end 0) (char=? (string-ref text (fx- end 1)) #\newline)) (loop (fx- end 1)) end))]
         [text (substring text 0 end)])
    (let loop ([i end] [count 0])
      (cond
        [(fx= i 0) text]
        [(char=? (string-ref text (fx- i 1)) #\newline)
         (if (fx= (fx+ count 1) n) (substring text i end) (loop (fx- i 1) (fx+ count 1)))]
        [else (loop (fx- i 1) count)]))))

(define (%exit-text link status)
  (let ([title (%title-of (link-agent link))]
        [ran (let ([program (link-ran link)]) (if program (format " It ran ~a." program) ""))])
    (cond
      [(condition? status)
       (format "~a could not start: ~a. Its command is ~s, in acp:agents.~a" title (%message-of status)
               (let ([a (tables:ref agents (link-agent link) #f)]) (and a (%agent-command a))) ran)]
      [(and (fixnum? status) (fx< status 0)) (format "~a was ended by signal ~a.~a" title (fx- 0 status) ran)]
      [else
       (let ([errors (processes:error-output (jsonrpc:connection-process (link-connection link)))])
         (string-append (format "~a exited with status ~a.~a" title status ran)
                        (if (and errors (fx> (bytevector-length errors) 0))
                            (string-append "\n" (%last-lines (utf8->string errors) 20))
                            "")))])))

;; The agent's children, one claude per session for Claude, live on in its
;; process group once it has ended, so the group is stopped before the
;; sessions are told.
(define (%link-exited! link status)
  (unless (link-stopped? link)
    (link-stopped?-set! link #t)
    (set! %links (remq link %links))
    (jsonrpc:stop! (link-connection link))
    (let ([text (%exit-text link status)])
      (for-each
        (lambda (s)
          (%exit-session! s)
          (%notice! s 'error text)
          (%changed! s))
        (%sessions-of link)))
    (%release-waiters! link)))

(define (%exit-session! s)
  (for-each (lambda (p) (let ([resume (%permission-resume p)]) (when resume (resume (lambda () %cancelled-outcome)))))
            (%session-permissions s))
  (%session-permissions-set! s '())
  (%session-prompts-set! s '())
  (%session-follow-ups-set! s '())
  (%session-cancelling?-set! s #f)
  (let ([link (%session-link s)])
    (%session-link-set! s #f)
    (when link (%refresh-query! link)))
  (%session-exited?-set! s #t)
  (%session-loading?-set! s #f)
  (%wake! s (let ([c (%refusal 'acp (format "~a has exited" (%title s)))]) (lambda () (raise c)))))

(define (%notified link method params)
  (cond
    [(equal? method "session/update")
     (let ([s (%session-of-id (ref params "sessionId"))] [update (ref params "update")])
       (when (and s (eq? (%session-link s) link) (pair? update))
         (%apply-update! s update)
         (%changed! s)))]
    [(equal? method "auth/status_update")
     (let ([state (ref params "state")])
       (%login! link (cond
                       [(equal? state "authenticated") (login logged-in)]
                       [(equal? state "unauthenticated") (login logged-out)]
                       [else (login unknown)])))]))

(define (%login! link state)
  (let ([agent-name (link-agent link)])
    (unless (eq? state (hashtable-ref %agent-logins agent-name (login unknown)))
      (hashtable-set! %agent-logins agent-name state)
      (for-each
        (lambda (s)
          (when (eq? state (login logged-out)) (%login-notice! s))
          (session-changed s))
        (filter (lambda (s) (eq? (%session-agent s) agent-name)) %sessions)))))

(define (%login-notice! s)
  (let ([link (or (%session-link s) (%running-link (%session-agent s)))])
    (%notice! s 'warning
      (string-append (%title s) " is not logged in"
                     (let ([text (and link (link-login-text link))]) (if text (string-append ": " text) ""))))))

(define (%agent-request link method params)
  (let ([s (%session-of-id (ref params "sessionId"))])
    (if (and (equal? method "session/request_permission") s (eq? (%session-link s) link))
        (%permission! s params)
        (raise (make-json-rpc-error json-rpc-method-not-found-code (string-append "method not found: " method))))))

(define (%permission-kind-of v)
  (cond
    [(equal? v "allow_always") (permission-kind allow-always)]
    [(equal? v "reject_once") (permission-kind reject-once)]
    [(equal? v "reject_always") (permission-kind reject-always)]
    [else (permission-kind allow-once)]))

(define (%selected o) `(("outcome" . (("outcome" . "selected") ("optionId" . ,(%permission-option-id o))))))

(define %cancelled-outcome '(("outcome" . (("outcome" . "cancelled")))))

(define (%responder-answer s p)
  (exists (lambda (entry)
            (let ([o (entry s p)])
              (and o (memq o (permission-options p)) o)))
          (hooks:entries permission-responders)))

(define (%permission! s params)
  (let* ([update (or (ref params "toolCall") '())]
         [id (or (ref update "toolCallId") "")]
         [known (hashtable-ref (%session-keys s) id #f)]
         [p (%make-permission id
              (%merged-tool (if known (entry-item known) (%new-tool id)) update)
              (let ([options (ref params "options")])
                (if (vector? options)
                    (map (lambda (o) (%make-permission-option (or (ref o "optionId") "") (or (ref o "name") "")
                                                              (%permission-kind-of (ref o "kind"))))
                         (vector->list options))
                    '()))
              #f)])
    (cond
      [(%session-cancelling? s) %cancelled-outcome]
      [(%responder-answer s p) => %selected]
      [else
       (suspend
         (lambda (resume)
           (%permission-resume-set! p resume)
           (%session-permissions-set! s (append (%session-permissions s) (list p)))
           (%changed! s)))])))

(define (%json-config-options alist)
  (list->vector (map (lambda (pair) (list (cons "configId" (car pair)) (cons "value" (cdr pair)))) alist)))

(define (%setup-params s options)
  (let* ([a (tables:ref agents (%session-agent s) #f)] [meta (and a (%agent-session-meta a))])
    (append (list (cons "cwd" (%session-directory s)) '("mcpServers" . #()))
            (if meta (list (cons "_meta" meta)) '())
            (if (null? options) '() (list (cons "configOptions" (%json-config-options options)))))))

;; A loaded session starts with the options set in it, since an agent may
;; forget them; Claude's adapter goes back to the default model.
(define (%request-setup! s)
  (let ([link (%session-link s)])
    (%when-ready! link
      (lambda ()
        (when (and (eq? (%session-link s) link) (%link-running? link))
          (cond
            [(%session-id s)
             (%session-loading?-set! s #t)
             (%send-async! link "session/load"
               (append (%setup-params s (%session-user-config s)) (list (cons "sessionId" (%session-id s))))
               (lambda (result) (%set-up! s link result #f))
               (lambda (e) (unless (jsonrpc:ended? e) (%set-up! s link #f e))))]
            [else
             (%send-async! link "session/new"
               (%setup-params s
                 (let ([a (tables:ref agents (%session-agent s) #f)] [chosen (%session-user-config s)])
                   (append (remp (lambda (pair) (assoc (car pair) chosen)) (if a (%agent-config-options a) '())) chosen)))
               (lambda (result) (%set-up! s link result #f))
               (lambda (e) (unless (jsonrpc:ended? e) (%set-up! s link #f e))))]))))))

(define (%set-up! s link result error)
  (when (eq? (%session-link s) link)
    (cond
      [error
       (%exit-session! s)
       (%notice! s 'error (format "~a refused the session: ~a" (%title s) (%message-of error)))
       (%maybe-stop-link! link)]
      [else
       (unless (%session-id s)
         (%session-id-set! s (ref result "sessionId")))
       (%apply-setup! s result)
       (%session-set-up?-set! s #t)
       (%session-loading?-set! s #f)
       (%send-waiting! s)])
    (%save!)
    (%changed! s)))

(define (%send-waiting! s)
  (when (and (%session-set-up? s) (null? (%session-prompts s)) (pair? (%session-follow-ups s)) (not (%session-exited? s)))
    (let ([text (car (%session-follow-ups s))])
      (%session-follow-ups-set! s (cdr (%session-follow-ups s)))
      (%send-prompt! s text))))

(define (%make-session! agent-name directory id)
  (let ([s (make-session agent-name directory id)])
    (when id
      (%session-user-config-set! s (%chosen-options-of agent-name id)))
    (set! %sessions (append %sessions (list s)))
    (when (eq? (hashtable-ref %agent-logins agent-name (login unknown)) (login logged-out))
      (%login-notice! s))
    s))

(define (%open! s)
  (let ([link (%link-for! (%session-agent s) (%session-directory s))])
    (%session-link-set! s link)
    (%request-setup! s)))

(define start
  (case-lambda
    [(agent-name directory) (start agent-name directory #f)]
    [(agent-name directory session-id)
     (%check-agent-name 'acp:start agent-name)
     (%check-directory 'acp:start directory)
     (unless (or (not session-id) (string? session-id))
       (assertion-violation 'acp:start "not a session id" session-id))
     (or (and session-id
              (find (lambda (s) (and (equal? (%session-id s) session-id) (not (%session-exited? s)))) %sessions))
         (let ([s (%make-session! agent-name directory session-id)])
           (%open! s)
           (%save!)
           (%changed! s)
           s))]))

(define (sessions) %sessions)

(define (session? v) (session-record? v))

(define (session-agent s)
  (%check-session 'acp:session-agent s)
  (%session-agent s))

(define (session-directory s)
  (%check-session 'acp:session-directory s)
  (%session-directory s))

(define (session-id s)
  (%check-session 'acp:session-id s)
  (%session-id s))

(define (session-title s)
  (%check-session 'acp:session-title s)
  (%session-title s))

(define (session-activity s)
  (%check-session 'acp:session-activity s)
  (%session-activity s))

(define (session-last-stop s)
  (%check-session 'acp:session-last-stop s)
  (%session-last-stop s))

(define (session-modes s)
  (%check-session 'acp:session-modes s)
  (%session-modes s))

(define (session-mode s)
  (%check-session 'acp:session-mode s)
  (%session-mode s))

(define (session-config-options s)
  (%check-session 'acp:session-config-options s)
  (%session-options s))

(define (session-commands s)
  (%check-session 'acp:session-commands s)
  (%session-commands s))

(define (session-plan s)
  (%check-session 'acp:session-plan s)
  (%session-plan s))

(define (session-usage s)
  (%check-session 'acp:session-usage s)
  (%session-usage s))

(define (session-permissions s)
  (%check-session 'acp:session-permissions s)
  (%session-permissions s))

(define (session-transcript s)
  (%check-session 'acp:session-transcript s)
  (%transcript s))

(define (session-connection s)
  (%check-session 'acp:session-connection s)
  (let ([link (%session-link s)])
    (and (%link-running? link) (link-connection link))))

(define (session-model s)
  (%check-session 'acp:session-model s)
  (find (lambda (o) (equal? (%config-option-category o) "model")) (%session-options s)))

(define (config-option-choice o)
  (unless (config-option? o)
    (assertion-violation 'acp:config-option-choice "not a configuration option" o))
  (find (lambda (c) (equal? (config-choice-value c) (config-option-value o))) (config-option-choices o)))

(define (config-option-value-name o)
  (unless (config-option? o)
    (assertion-violation 'acp:config-option-value-name "not a configuration option" o))
  (let ([c (config-option-choice o)])
    (if c (config-choice-name c) (config-option-value o))))

(define (session-takes-prompts? s)
  (%check-session 'acp:session-takes-prompts? s)
  (let ([link (%session-link s)]) (and link (link-takes-prompts? link) #t)))

(define (session-steers? s)
  (%check-session 'acp:session-steers? s)
  (let ([link (%session-link s)]) (and link (link-steers? link) #t)))

(define (session-queue s)
  (%check-session 'acp:session-queue s)
  (values (map prompt-text (if (pair? (%session-prompts s)) (cdr (%session-prompts s)) '()))
          (%session-follow-ups s)))

(define (agent-login agent-name)
  (unless (symbol? agent-name)
    (assertion-violation 'acp:agent-login "not an agent's name" agent-name))
  (hashtable-ref %agent-logins agent-name (login unknown)))

(define (close! s)
  (%check-session 'acp:close! s)
  (when (memq s %sessions)
    (set! %sessions (remq s %sessions))
    (let ([link (%session-link s)])
      (when (and (%link-running? link) (%session-id s) (link-can-close? link))
        (%send-async! link "session/close" (list (cons "sessionId" (%session-id s)))
          (lambda (result) (void)) (lambda (e) (void))))
      (%exit-session! s)
      (when link (%maybe-stop-link! link)))
    (%save!)
    (%changed! s)))

(define (%call s who method params)
  (let ([link (%session-link s)])
    (unless (%link-running? link)
      (%refuse who (format "~a has exited" (%title s))))
    (guard (e [(json-rpc-error? e) (raise (%refusal who (%message-of e)))]
              [(jsonrpc:ended? e) (raise (%refusal who (format "~a has ended" (%title s))))])
      (jsonrpc:request (link-connection link) method params #f))))

(define fork!
  (case-lambda
    [(s)
     (%check-session 'acp:fork! s)
     (%fork! s '() (%session-entries s))]
    [(s message)
     (%check-session 'acp:fork! s)
     (let ([e (and (user-message? message) (hashtable-ref (%session-keys s) (item-key message) #f))])
       (unless (and e (eq? (entry-kind e) 'user) (eq? (%entry-item e) message))
         (assertion-violation 'acp:fork! "not a message of yours in the session" message))
       (let ([cursor (hashtable-ref (%session-cursors s) (entry-key e) #f)] [before (cdr (memq e (%session-entries s)))])
         (cond
           [cursor (%fork! s (list (cons "cursorId" cursor)) before)]
           [(for-all (lambda (b) (eq? (entry-kind b) 'notice)) before) (%fresh-copy! s)]
           [else (%refuse 'acp:fork! (format "~a cannot fork before this message" (%title s)))])))]))

;; The agent gives no cursor before a session's first message, and the
;; conversation before it is empty, so the copy is a new session.
(define (%fresh-copy! s)
  (unless (%link-running? (%session-link s))
    (%refuse 'acp:fork! (format "~a has exited" (%title s))))
  (let ([copy (%make-session! (%session-agent s) (%session-directory s) #f)])
    (%session-user-config-set! copy (%session-user-config s))
    (%open! copy)
    (%save!)
    (%changed! copy)
    copy))

(define (%fork! s params entries)
  (let ([link (%session-link s)])
    (unless (and (%link-running? link) (link-can-fork? link))
      (%refuse 'acp:fork! (format "~a cannot fork a session" (%title s))))
    (let* ([result (%call s 'acp:fork! "session/fork"
                     (append (%setup-params s '()) (list (cons "sessionId" (%session-id s))) params))]
           [copy (%make-session! (%session-agent s) (%session-directory s) (ref result "sessionId"))])
      (%session-link-set! copy link)
      (for-each (lambda (e) (%add-entry! copy (make-entry (entry-kind e) (entry-key e) (entry-pieces e) (entry-item e))))
                (reverse entries))
      (%apply-setup! copy result)
      (%session-set-up?-set! copy #t)
      (%save!)
      (%changed! copy)
      copy)))

(define (restart! s)
  (%check-session 'acp:restart! s)
  (when (%link-live? (%session-link s))
    (%refuse 'acp:restart! (format "~a is running" (%title s))))
  (unless (%session-id s)
    (%refuse 'acp:restart! (format "~a made no session to load" (%title s))))
  (%clear-transcript! s)
  (%session-exited?-set! s #f)
  (%session-set-up?-set! s #f)
  (%session-last-stop-set! s #f)
  (%open! s)
  (%changed! s))

(define (%time-of text)
  (and (string? text) (fx>= (string-length text) 19)
       (let ([n (lambda (from to) (string->number (substring text from to)))])
         (let ([parts (list (n 17 19) (n 14 16) (n 11 13) (n 8 10) (n 5 7) (n 0 4))])
           (and (for-all fixnum? parts)
                (date->time-utc (apply make-date 0 (append parts '(0)))))))))

(define (%release-hold! link)
  (link-holds-set! link (fx- (link-holds link) 1))
  (%maybe-stop-link! link))

;; The hold is released where the answer arrives, not as the task unwinds,
;; so a task stopped or cancelled while it waits still lets the program
;; stop once the listing is answered.
(define (saved-sessions agent-name directory)
  (%check-agent-name 'acp:saved-sessions agent-name)
  (%check-directory 'acp:saved-sessions directory)
  (let ([link (%link-for! agent-name directory)] [task (current-task)] [title (%title-of agent-name)])
    (link-holds-set! link (fx+ (link-holds link) 1))
    (let ([result
           (suspend
             (lambda (resume)
               (define (tell! thunk)
                 (unless (eq? (task-state task) 'done) (resume thunk)))
               (define (refused! message)
                 (let ([c (%refusal 'acp:saved-sessions message)]) (tell! (lambda () (raise c)))))
               (%when-ready! link
                 (lambda ()
                   (if (%link-running? link)
                       (%send-async! link "session/list" (list (cons "cwd" directory))
                         (lambda (result) (%release-hold! link) (tell! (lambda () result)))
                         (lambda (e)
                           (%release-hold! link)
                           (refused! (if (jsonrpc:ended? e) (format "~a has ended" title) (%message-of e)))))
                       (begin
                         (%release-hold! link)
                         (refused! (format "~a has exited" title))))))))])
      (let ([found (ref result "sessions")])
        (if (vector? found)
            (list-sort %newer?
              (map (lambda (v) (%make-saved-session (or (ref v "sessionId") "") (ref v "title") (%time-of (ref v "updatedAt"))))
                   (vector->list found)))
            '())))))

;; ACP leaves the order of a list of sessions to the agent.
(define (%newer? a b)
  (let ([ta (saved-session-updated a)] [tb (saved-session-updated b)])
    (and ta (or (not tb) (time>? ta tb)))))

(define (%check-text who text)
  (unless (string? text)
    (assertion-violation who "not a string" text)))

(define (%check-live who s)
  (when (%session-exited? s)
    (%refuse who (format "~a has exited" (%title s)))))

(define (%send-prompt! s text)
  (let ([link (%session-link s)] [p (make-prompt text)] [first? (null? (%session-prompts s))])
    (%session-prompts-set! s (append (%session-prompts s) (list p)))
    (when first? (%user-message! s text #f))
    (%send-async! link "session/prompt"
      (list (cons "sessionId" (%session-id s)) (cons "prompt" (vector (list '("type" . "text") (cons "text" text)))))
      (lambda (result) (%prompt-answered! s p result #f))
      (lambda (e) (unless (jsonrpc:ended? e) (%prompt-answered! s p #f e))))))

(define (%stop-of v)
  (cond
    [(equal? v "max_tokens") (stop max-tokens)]
    [(equal? v "max_turn_requests") (stop max-turn-requests)]
    [(equal? v "refusal") (stop refusal)]
    [(equal? v "cancelled") (stop cancelled)]
    [else (stop end-turn)]))

;; A text sent while a turn runs shows as your message once the prompt
;; before it is answered, when the agent has read it.
(define (%prompt-answered! s p result error)
  (when (memq p (%session-prompts s))
    (let ([head? (eq? p (car (%session-prompts s)))])
      (%session-prompts-set! s (remq p (%session-prompts s)))
      (cond
        [error
         (%session-last-stop-set! s (stop error))
         (%notice! s 'error (%message-of error))
         (prompt-refused s (prompt-text p))]
        [else (%session-last-stop-set! s (%stop-of (ref result "stopReason")))])
      (when (and head? (pair? (%session-prompts s)) (not (%session-cancelling? s)))
        (%user-message! s (prompt-text (car (%session-prompts s))) #f))
      (when (null? (%session-prompts s))
        (cond
          [(%session-cancelling? s)
           (%session-cancelling?-set! s #f)
           (%notice! s 'info "Cancelled")
           (%wake! s void)]
          [else (%send-waiting! s)])))
    (%changed! s)))

(define (send! s text)
  (%check-session 'acp:send! s)
  (%check-text 'acp:send! text)
  (%check-live 'acp:send! s)
  (if (or (not (%session-set-up? s))
          (and (pair? (%session-prompts s)) (not (link-takes-prompts? (%session-link s)))))
      (%session-follow-ups-set! s (append (%session-follow-ups s) (list text)))
      (%send-prompt! s text))
  (%changed! s))

(define (follow-up! s text)
  (%check-session 'acp:follow-up! s)
  (%check-text 'acp:follow-up! text)
  (%check-live 'acp:follow-up! s)
  (if (and (%session-set-up? s) (null? (%session-prompts s)) (null? (%session-follow-ups s)))
      (%send-prompt! s text)
      (%session-follow-ups-set! s (append (%session-follow-ups s) (list text))))
  (%changed! s))

(define (send-now! s text)
  (%check-session 'acp:send-now! s)
  (%check-text 'acp:send-now! text)
  (%check-live 'acp:send-now! s)
  (unless (%session-set-up? s)
    (%refuse 'acp:send-now! (format "~a is starting" (%title s))))
  (unless (session-steers? s)
    (%refuse 'acp:send-now! (format "~a takes no text into a running turn" (%title s))))
  (let ([result (%call s 'acp:send-now! "_session/steering"
                  (list (cons "sessionId" (%session-id s))
                        (cons "prompt" (vector (list '("type" . "text") (cons "text" text))))
                        '("_meta" . (("steering" . (("idleBehavior" . "promptRequired")))))))])
    (if (equal? (ref result "outcome") "promptRequired")
        (%send-prompt! s text)
        (%user-message! s text #t))
    (%changed! s)))

(define (take-queue! s)
  (%check-session 'acp:take-queue! s)
  (let ([texts (%session-follow-ups s)])
    (%session-follow-ups-set! s '())
    (%changed! s)
    texts))

(define (%answer! s p outcome)
  (when (memq p (%session-permissions s))
    (%session-permissions-set! s (remq p (%session-permissions s)))
    ((%permission-resume p) (lambda () outcome))))

(define (answer-permission! s p o)
  (%check-session 'acp:answer-permission! s)
  (unless (permission? p)
    (assertion-violation 'acp:answer-permission! "not a permission" p))
  (unless (or (not o) (memq o (permission-options p)))
    (assertion-violation 'acp:answer-permission! "not one of the permission's options" o))
  (when (memq p (%session-permissions s))
    (%answer! s p (if o (%selected o) %cancelled-outcome))
    (%changed! s)))

(define (cancel! s)
  (%check-session 'acp:cancel! s)
  (when (null? (%session-prompts s))
    (%refuse 'acp:cancel! (format "~a is not working" (%title s))))
  (let ([texts (append (map prompt-text (cdr (%session-prompts s))) (%session-follow-ups s))])
    (%session-follow-ups-set! s '())
    (%session-cancelling?-set! s #t)
    (for-each (lambda (p) (%answer! s p %cancelled-outcome)) (%session-permissions s))
    (jsonrpc:notify (link-connection (%session-link s)) "session/cancel" (list (cons "sessionId" (%session-id s))))
    (%changed! s)
    (suspend (lambda (resume) (%session-waiters-set! s (cons resume (%session-waiters s)))))
    texts))

(define (set-mode! s m)
  (%check-session 'acp:set-mode! s)
  (unless (mode? m)
    (assertion-violation 'acp:set-mode! "not a mode" m))
  (%call s 'acp:set-mode! "session/set_mode" (list (cons "sessionId" (%session-id s)) (cons "modeId" (mode-id m))))
  (%session-mode-set! s (or (%mode-named s (mode-id m)) m))
  (%changed! s))

(define (set-config-option! s o value)
  (%check-session 'acp:set-config-option! s)
  (unless (config-option? o)
    (assertion-violation 'acp:set-config-option! "not a configuration option" o))
  (unless (find (lambda (c) (equal? (config-choice-value c) value)) (config-option-choices o))
    (assertion-violation 'acp:set-config-option! "not a value of the option's choices" value))
  (let ([result (%call s 'acp:set-config-option! "session/set_config_option"
                  (list (cons "sessionId" (%session-id s)) (cons "configId" (config-option-id o)) (cons "value" value)))])
    (when (vector? (ref result "configOptions"))
      (%session-options-set! s (%options-of (ref result "configOptions"))))
    (%session-user-config-set! s
      (append (remp (lambda (pair) (equal? (car pair) (config-option-id o))) (%session-user-config s))
              (list (cons (config-option-id o) value))))
    (%save!)
    (%changed! s)))

;; The configuration's agents are set after this body runs, and so before
;; the task starts.
(let ([saved (%saved-sessions)])
  (unless (null? saved)
    (spawn-task
      (lambda (restore)
        (for-each
          (lambda (v)
            (let ([s (make-session (vector-ref v 0) (vector-ref v 1) (vector-ref v 2))])
              (%session-user-config-set! s (%chosen-options-of (vector-ref v 0) (vector-ref v 2)))
              (set! %sessions (append %sessions (list s)))
              (cond
                [(tables:ref agents (%session-agent s) #f) (%open! s)]
                [else
                 (%session-exited?-set! s #t)
                 (%notice! s 'error (format "~a is not in acp:agents" (%session-agent s)))])
              (%changed! s)))
          saved)))))

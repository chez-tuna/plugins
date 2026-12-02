#!tuna
(import (acp) (chat) (ask) (buffers) (document) (views) (layout) (keys) (commands) (modes) (jsonrpc) (web) (haml)
        (hooks) (tables) (options) (saved) (json))

(options:define-option agent acp:claude symbol? "The agent a new chat starts, a name in acp:agents.")

(saved:define-saved prompt-history '() (lambda (v) (and (list? v) (for-all string? v))))

(saved:define-saved drafts '()
  (lambda (v) (and (list? v) (for-all (lambda (d) (and (pair? d) (string? (car d)) (string? (cdr d)))) v))))

(tables:define-table keymap "Keys anywhere in an ACP chat.")

(hooks:define-hook %mode-hook)

(modes:define-major-mode mode (parent chat:mode) (lighter "Agent") (keymap keymap) (hook %mode-hook) (plugin-only #t))

(define (%refuse-edits node edit) #f)

(define (%attribute node name) (document:node-attribute node name #f))

(define (%draw-plan node view)
  (haml (:div.acp-chat-plan.chat-block ([data-open (%attribute node 'open)]) (views:draw-children view node))))

(define (%draw-plan-entry node view)
  (haml (:div.acp-chat-plan-entry ([data-status (symbol->string (%attribute node 'status))]) (views:draw-children view node))))

(buffers:define-kind plan (content nodes) (consent %refuse-edits) (draw %draw-plan))
(buffers:define-kind %plan-entry (consent %refuse-edits) (draw %draw-plan-entry))

(define (current-session)
  (let ([c (chat:current)])
    (and (acp:session? c) c)))

(define (%current-session who)
  (or (current-session) (error who "not in an agent chat")))

(define (%title s) (acp:agent-title (acp:session-agent s)))

(define (%line s) (if (and (fx> (string-length s) 0) (char=? (string-ref s (fx- (string-length s) 1)) #\newline)) s (string-append s "\n")))

(define (%first-line s)
  (let loop ([i 0])
    (cond [(fx= i (string-length s)) s] [(char=? (string-ref s i) #\newline) (substring s 0 i)] [else (loop (fx+ i 1))])))

(define (%last-line s)
  (let* ([s (let trim ([n (string-length s)])
              (if (and (fx> n 0) (char=? (string-ref s (fx- n 1)) #\newline)) (trim (fx- n 1)) (substring s 0 n)))])
    (let loop ([i (string-length s)])
      (cond [(fx= i 0) s] [(char=? (string-ref s (fx- i 1)) #\newline) (substring s i (string-length s))] [else (loop (fx- i 1))]))))

(define (%join strings separator)
  (if (null? strings)
      '()
      (cons (car strings) (apply append (map (lambda (s) (list separator s)) (cdr strings))))))

;; chat keeps an item's datum until the item is a new value, and acp
;; changes no record when a reply stops being written or its turn ends,
;; so the item drawn carries both.
(define-record-type (%decorated %make-decorated %decorated?)
  (sealed #t)
  (fields item writing? stop))

(define (%item-of x) (if (%decorated? x) (%decorated-item x) x))

(define (%ending-reply items)
  (let loop ([items items] [reply #f])
    (cond
      [(null? items) reply]
      [(acp:reply? (car items)) (loop (cdr items) (car items))]
      [(acp:user-message? (car items)) (loop (cdr items) #f)]
      [else (loop (cdr items) reply)])))

(define (%items s)
  (let* ([items (acp:session-transcript s)]
         [last (and (pair? items) (car (last-pair items)))]
         [writing (and (acp:session-working? s) last (or (acp:reply? last) (acp:thought? last)) last)]
         [stop (and (not (acp:session-working? s)) (acp:session-last-stop s))]
         [ending (and stop (%ending-reply items))])
    (map (lambda (item)
           (cond
             [(eq? item writing) (%make-decorated item #t #f)]
             [(eq? item ending) (%make-decorated item #f stop)]
             [else item]))
         items)))

(define (%item-key x) (acp:item-key (%item-of x)))

;; A session the agent never made has no id to load again.
(define (%restartable? s)
  (and (eq? (acp:session-activity s) (acp:activity exited)) (acp:session-id s) (memq s (acp:sessions)) #t))

;; A loaded session's replay can be long, so its Markdown is converted as
;; history, away from the editor; what the agent says after it is
;; converted at once, so a finished reply never shows unconverted.
(define %replayed (make-weak-eq-hashtable))

(define (%replayed! s old new)
  (when (eq? old (acp:activity starting))
    (let ([keys (make-hashtable equal-hash equal?)])
      (for-each (lambda (item) (hashtable-set! keys (acp:item-key item) #t)) (acp:session-transcript s))
      (hashtable-set! %replayed s keys))))

(define (%text-state s item writing?)
  (cond
    [writing? (chat:text-state streaming)]
    [(eq? (acp:session-activity s) (acp:activity starting)) (chat:text-state history)]
    [(let ([keys (hashtable-ref %replayed s #f)]) (and keys (hashtable-contains? keys (acp:item-key item))))
     (chat:text-state history)]
    [else (chat:text-state live)]))

(define (%diffs call) (filter acp:diff? (acp:tool-call-content call)))

(define (%line-count text)
  (if (and text (fx> (string-length text) 0))
      (fx+ (fold-left (lambda (n c) (if (char=? c #\newline) (fx+ n 1) n)) 0 (string->list text))
           (if (char=? (string-ref text (fx- (string-length text) 1)) #\newline) 0 1))
      0))

(define (%tool-header call)
  (let* ([diffs (%diffs call)] [status (acp:tool-call-status call)]
         [details (filter values
                    (list (and (pair? diffs)
                               (string-append "+" (number->string (apply + (map (lambda (d) (%line-count (acp:diff-new-text d))) diffs)))
                                              " -" (number->string (apply + (map (lambda (d) (%line-count (acp:diff-old-text d))) diffs)))))
                          (and (not (eq? status (acp:tool-status done))) (symbol->string status))))])
    (chat:header '() (%first-line (acp:tool-call-title call))
                 (if (null? details) "" (chat:detail '() (apply string-append " · " (%join details " · "))))
                 "\n")))

(define (%diff-datums diffs)
  (let loop ([diffs diffs] [j 0] [acc '()])
    (if (null? diffs)
        (reverse acc)
        (let ([d (car diffs)])
          (loop (cdr diffs) (fx+ j 1)
                (cons (apply chat:diff (list (cons 'key (cons 'diff j))) (chat:changed-lines (acp:diff-old-text d) (acp:diff-new-text d)))
                      acc))))))

(define (%output call) (apply string-append (%join (filter string? (acp:tool-call-content call)) "\n")))

(define (%input-text call)
  (let ([input (acp:tool-call-input call)])
    (and (not (null? input)) (not (eq? input 'null)) (json->string input))))

(define (%tool-datum call open?)
  (let* ([status (acp:tool-call-status call)] [unfolded? (open? 0 #f)] [output (%output call)] [input (%input-text call)])
    (apply chat:tool-call (list (cons 'key (acp:item-key call)) (cons 'state status) (cons 'open unfolded?))
      (%tool-header call)
      (cond
        [unfolded?
         (append (if input (list (chat:output '((key . input)) (%line input))) '())
                 (if (string=? output "") '() (list (chat:output '((key . output)) (%line output))))
                 (%diff-datums (%diffs call)))]
        [(and (eq? status (acp:tool-status running)) (not (string=? output "")))
         (list (chat:output '((key . last)) (%line (%last-line output))))]
        [else '()]))))

(define (%item-datum s x open?)
  (let* ([item (%item-of x)] [k (acp:item-key item)] [writing? (and (%decorated? x) (%decorated-writing? x))])
    (cond
      [(acp:user-message? item)
       (apply chat:user-message (list (cons 'key k))
         (chat:markdown-blocks (acp:user-message-text item) (%text-state s item #f) 0))]
      [(acp:reply? item)
       (apply chat:reply (list (cons 'key k) (cons 'stop (and (%decorated? x) (%decorated-stop x))))
         (chat:markdown-blocks (acp:reply-text item) (%text-state s item writing?) 0))]
      [(acp:thought? item)
       (let ([unfolded? (open? 0 (or writing? (chat:thinking-shown?)))])
         (apply chat:thinking (list (cons 'key k) (cons 'open unfolded?))
           (chat:header '() (if writing? "Thinking…\n" "Thinking\n"))
           (if unfolded? (chat:markdown-blocks (acp:thought-text item) (%text-state s item writing?) 0) '())))]
      [(acp:tool-call? item) (%tool-datum item open?)]
      [(acp:notice? item)
       (chat:notice (list (cons 'key k) (cons 'level (acp:notice-level item))) (%line (acp:notice-text item)))]
      [else #f])))

(define (%item-text x)
  (let ([item (%item-of x)])
    (cond
      [(acp:user-message? item) (acp:user-message-text item)]
      [(acp:reply? item) (acp:reply-text item)]
      [(acp:thought? item) (acp:thought-text item)]
      [else #f])))

(define (%location s x part-key)
  (let ([item (%item-of x)])
    (and (acp:tool-call? item) (pair? (acp:tool-call-locations item))
         (let ([l (car (acp:tool-call-locations item))])
           (cons (car l) (or (cdr l) 1))))))

(define (%answer-key option)
  (let ([kind (acp:permission-option-kind option)])
    (cond
      [(eq? kind (acp:permission-kind allow-once)) "y"]
      [(eq? kind (acp:permission-kind allow-always)) "!"]
      [(eq? kind (acp:permission-kind reject-once)) "n"]
      [else #f])))

(define (%permission-datum s p)
  (let ([call (acp:permission-tool-call p)])
    (apply chat:question '()
      (chat:header '() (%first-line (acp:tool-call-title call)) "\n")
      (append
        (%diff-datums (%diffs call))
        (list (chat:answers
                (list (cons 'key 'answers)
                      (cons 'answers
                            (map (lambda (o j)
                                   (let ([key (%answer-key o)])
                                     (list (cons 'label (if key
                                                            (string-append (acp:permission-option-name o) " (" key ")")
                                                            (acp:permission-option-name o)))
                                           (cons 'key key)
                                           (cons 'value j))))
                                 (acp:permission-options p) (iota (length (acp:permission-options p)))))))
              (chat:actions '() (chat:cancel-button '() "Cancel") "\n"))))))

;; An answer is drawn in the buffer, which holds plain data only, so it
;; carries its option's place among the permission's options.
(define (%answer-permission s p j) (acp:answer-permission! s p (list-ref (acp:permission-options p) j)))

(define (%cancel-permission s p) (acp:answer-permission! s p #f))

(define (%plan-marker status)
  (cond
    [(eq? status (acp:plan-status completed)) "✓ "]
    [(eq? status (acp:plan-status in-progress)) "→ "]
    [else "○ "]))

(define (%plan-datums s open-plan?)
  (let ([entries (acp:session-plan s)])
    (if (null? entries)
        '()
        (let* ([open? (open-plan? 'plan #t)]
               [done? (lambda (e) (eq? (acp:plan-entry-status e) (acp:plan-status completed)))]
               [numbered (map cons (iota (length entries)) entries)]
               [shown (if open?
                          numbered
                          (let ([next (find (lambda (n) (not (done? (cdr n)))) numbered)]) (if next (list next) '())))])
          (list
            (apply plan (list (cons 'key 'plan) (cons 'open open?))
              (chat:header '() "Plan"
                (chat:detail '() (string-append " · " (number->string (length (filter done? entries))) " of "
                                                (number->string (length entries)) " done"))
                "\n")
              (map (lambda (n)
                     (let ([status (acp:plan-entry-status (cdr n))])
                       (%plan-entry (list (cons 'key (car n)) (cons 'status status))
                         (%plan-marker status) (%line (acp:plan-entry-text (cdr n))))))
                   shown)))))))

(define (%activity-text s)
  (let ([activity (acp:session-activity s)])
    (cond
      [(eq? (acp:agent-login (acp:session-agent s)) (acp:login logged-out)) "logged out"]
      [(eq? activity (acp:activity working))
       (let ([running (filter (lambda (i) (and (acp:tool-call? i) (eq? (acp:tool-call-status i) (acp:tool-status running))))
                              (acp:session-transcript s))])
         (if (or (null? running) (eq? (acp:tool-call-kind (car (last-pair running))) (acp:tool-kind other)))
             "working"
             (let ([kind (symbol->string (acp:tool-call-kind (car (last-pair running))))])
               (string-append "running " (string (char-upcase (string-ref kind 0))) (substring kind 1 (string-length kind))))))]
      [else (symbol->string activity)])))

(define (%model-text s)
  (let ([o (acp:session-model s)])
    (and o
         (let ([choice (find (lambda (c) (equal? (acp:config-choice-value c) (acp:config-option-value o))) (acp:config-option-choices o))])
           (if choice (acp:config-choice-name choice) (acp:config-option-value o))))))

(define (%status s)
  (let ([usage (acp:session-usage s)] [mode (acp:session-mode s)])
    (list (%title s)
          (%model-text s)
          (and mode (acp:mode-name mode))
          (%activity-text s)
          (and usage (chat:share-text (/ (acp:usage-used usage) (acp:usage-size usage))))
          (and usage (acp:usage-cost usage) (chat:cost-text (acp:usage-cost usage))))))

(define (%commands s)
  (map (lambda (c) (cons (acp:slash-command-name c) (acp:slash-command-description c))) (acp:session-commands s)))

(define (%deliver s text tell!)
  (when (eq? (acp:session-activity s) (acp:activity exited))
    (let ([keys (keys:where-is (web:current-client) chat:restart)])
      (chat:refuse (string-append (%title s) " has exited; restart with " (if (pair? keys) (car keys) "M-x chat:restart")))))
  (tell! s text))

(define (%send s text) (%deliver s text acp:send!))

(define (%follow-up s text) (%deliver s text acp:follow-up!))

(define (%send-now s text)
  (%deliver s text
    (lambda (s text)
      (unless (acp:session-steers? s)
        (chat:refuse (string-append (%title s) " takes no text into a running turn")))
      (acp:send-now! s text))))

(define (%fork s message)
  (let ([copy (acp:fork! s message)])
    (chat:set-prompt! copy (acp:user-message-text message))
    (chat:show! copy)))

(define (%activity s) (symbol->string (acp:session-activity s)))

(chat:define-source source
  (conversation? acp:session?)
  (conversations acp:sessions)
  (title %title)
  (mode mode)
  (directory acp:session-directory)
  (session acp:session-id)
  (start (lambda (folder) (acp:start (agent) folder)))
  (items %items)
  (item-key %item-key)
  (draw-item %item-datum)
  (activity %activity)
  (working? acp:session-working?)
  (history prompt-history)
  (drafts drafts)
  (send %send)
  (follow-up %follow-up)
  (send-now %send-now)
  (cancel acp:cancel!)
  (take-queue acp:take-queue!)
  (refused? acp:refused?)
  (item-text %item-text)
  (location %location)
  (questions acp:session-permissions)
  (question-id acp:permission-id)
  (draw-question %permission-datum)
  (answer %answer-permission)
  (cancel-question %cancel-permission)
  (queue acp:session-queue)
  (status %status)
  (commands %commands)
  (above %plan-datums)
  (kill acp:close!)
  (fork %fork)
  (restart acp:restart!)
  (restartable? %restartable?))

(define (%ask-while-working s question)
  (or (not (acp:session-working? s)) (ask:y-or-n? question)))

(commands:define-command (open [new? (and (commands:prefix-argument) #t)])
  "Shows the ACP chat used last in the current buffer's project, point in its prompt, starting a session of acp-chat:agent when there is none; with C-u, always a new one."
  (chat:open source new?))

(commands:define-command (new-session)
  "Closes the chat's session and goes on in a new one in the same buffer, the prompt kept; asks first while the agent works."
  (let ([s (%current-session 'acp-chat:new-session)])
    (when (%ask-while-working s (string-append (%title s) " is working; stop it and start a new session? "))
      (chat:replace! s (acp:start (acp:session-agent s) (acp:session-directory s)))
      (acp:close! s))))

(commands:define-command (cycle-mode)
  "Sets the agent's next mode, after the last the first."
  (let* ([s (%current-session 'acp-chat:cycle-mode)] [modes (acp:session-modes s)])
    (when (null? modes)
      (error 'acp-chat:cycle-mode (string-append (%title s) " has no modes")))
    (let* ([current (memq (acp:session-mode s) modes)]
           [next (if (and current (pair? (cdr current))) (cadr current) (car modes))])
      (acp:set-mode! s next)
      (ask:message (string-append "Session mode: " (acp:mode-name next))))))

(commands:define-command (stop)
  "Closes the session and kills its chat, asking first while the agent works."
  (let ([s (%current-session 'acp-chat:stop)])
    (when (%ask-while-working s (string-append (%title s) " is working; stop it and end the chat? "))
      (acp:close! s))))

(commands:define-command (show-events)
  "Shows the events log of the chat's agent in another view."
  (let* ([s (%current-session 'acp-chat:show-events)] [connection (acp:session-connection s)])
    (unless connection
      (error 'acp-chat:show-events (string-append (%title s) " has exited")))
    (layout:display-buffer (jsonrpc:events-buffer connection))
    (void)))

(define (%absolute s path)
  (if (and (fx> (string-length path) 0) (char=? (string-ref path 0) #\/))
      path
      (let ([dir (acp:session-directory s)])
        (string-append dir (if (char=? (string-ref dir (fx- (string-length dir) 1)) #\/) "" "/") path))))

;; A read reports where it read too, so only a call that changes files
;; names its locations as edited: a read's would warn of an unsaved
;; buffer the agent never touched.
(define (%tool-call-ended s call)
  (when (eq? (acp:tool-call-status call) (acp:tool-status done))
    (let ([paths (append (map acp:diff-path (%diffs call))
                         (if (memq (acp:tool-call-kind call) (list (acp:tool-kind edit) (acp:tool-kind delete) (acp:tool-kind move)))
                             (map car (acp:tool-call-locations call))
                             '()))])
      (chat:files-edited! s
        (fold-right (lambda (path acc) (if (member path acc) acc (cons path acc)))
                    '()
                    (map (lambda (path) (%absolute s path)) (filter (lambda (path) (not (string=? path ""))) paths)))))))

(keys:bind! keymap "C-c C-n" new-session)
(keys:bind! keymap "C-c C-a" cycle-mode)

(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list new-session cycle-mode stop show-events))

(tables:set! chat:block-kinds plan)

(tables:set! web:stylesheets 'acp-chat "acp-chat/acp-chat.css")

(hooks:add! acp:session-changed chat:changed!)
(hooks:add! acp:activity-changed %replayed!)
(hooks:add! acp:tool-call-ended %tool-call-ended)
(hooks:add! acp:prompt-refused chat:put-back!)

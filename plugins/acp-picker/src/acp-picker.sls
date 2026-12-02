#!tuna
(import (acp) (acp-chat) (chat) (completion) (ask) (commands) (keys) (views) (faces) (tables))

(completion:define-category agent-category "ACP agents, valued by the agent's name.")

(completion:define-category session-category "An agent's saved sessions of a folder, valued by the saved session.")

(completion:define-category choice-category "An ACP session's modes, configuration options and their choices.")

(completion:define-category command-category "An ACP agent's commands, valued by the command.")

(define (%current-buffer)
  (let ([v (views:current)])
    (and v (views:buffer v))))

(define (%current-session who)
  (or (acp-chat:current-session) (error who "not in an agent chat")))

(define (%title s) (acp:agent-title (acp:session-agent s)))

(define (%first-line s)
  (let loop ([i 0])
    (cond
      [(fx= i (string-length s)) s]
      [(char=? (string-ref s i) #\newline) (substring s 0 i)]
      [else (loop (fx+ i 1))])))

(define (%join strings separator)
  (if (null? strings)
      ""
      (fold-left (lambda (joined s) (string-append joined separator s)) (car strings) (cdr strings))))

(define (%ask-while-working s question)
  (or (not (acp:session-working? s)) (ask:y-or-n? question)))

(define (%choose question choices choice-category default)
  (completion:read question
    (list (completion:source
            (candidates (list->vector choices))
            (in-order)
            (category choice-category)))
    #f
    default))

(define (%check-choices who choices none)
  (when (null? choices)
    (error who none))
  choices)

(define (%folder who)
  (let ([b (%current-buffer)])
    (unless b (error who "no buffer is current"))
    (chat:folder-for b)))

(define (%read-agent)
  (let* ([first (acp-chat:agent)]
         [names (map car (tables:entries acp:agents))]
         [ordered (if (memq first names) (cons first (remq first names)) names)])
    (%choose "Start a chat with: "
      (%check-choices 'acp-picker:start (map (lambda (name) (cons (acp:agent-title name) name)) ordered) "no agent is in acp:agents")
      agent-category #f)))

(commands:define-command (start [agent (%read-agent)])
  "Shows a new chat with AGENT, a name in acp:agents, in the current buffer's project."
  (unless (and (symbol? agent) (tables:ref acp:agents agent #f))
    (assertion-violation 'acp-picker:start "not an agent of acp:agents" agent))
  (chat:show! (acp:start agent (%folder 'acp-picker:start))))

(define (%session-text saved)
  (or (acp:saved-session-title saved) (acp:saved-session-id saved)))

(define (%resume-agent)
  (let ([s (acp-chat:current-session)])
    (if s (acp:session-agent s) (acp-chat:agent))))

(define (%read-session agent folder)
  (%choose "Resume session: "
    (%check-choices 'acp-picker:resume
      (map (lambda (saved) (cons (%session-text saved) saved)) (acp:saved-sessions agent folder))
      (string-append "no saved session in " folder))
    session-category #f))

(define (%live-on agent id)
  (find (lambda (s)
          (and (eq? (acp:session-agent s) agent) (equal? (acp:session-id s) id)
               (not (eq? (acp:session-activity s) (acp:activity exited)))))
        (acp:sessions)))

;; The chat's session is closed after the one read is started, so an agent
;; holding no other session is not stopped only to start again.
(define (%resume! s agent folder saved)
  (let ([id (acp:saved-session-id saved)])
    (cond
      [(%live-on agent id) => chat:show!]
      [(not s) (chat:show! (acp:start agent folder id))]
      [(%ask-while-working s (string-append (%title s) " is working; stop it and resume another session? "))
       (chat:replace! s (acp:start agent (acp:session-directory s) id))
       (acp:close! s)])))

(commands:define-command (resume [saved (%read-session (%resume-agent) (%folder 'acp-picker:resume))])
  "Goes on in SAVED, one of the agent's sessions of the chat's folder, asking first while the agent works; outside a chat, starts a chat on it."
  (unless (acp:saved-session? saved)
    (assertion-violation 'acp-picker:resume "not a saved session" saved))
  (%resume! (acp-chat:current-session) (%resume-agent) (%folder 'acp-picker:resume) saved))

(define (%choice-text c) (acp:config-choice-name c))

(define (%read-choice question o)
  (let ([current (acp:config-option-choice o)])
    (%choose question
      (map (lambda (c) (cons (%choice-text c) c)) (acp:config-option-choices o))
      choice-category (and current (%choice-text current)))))

(define (%set-choice! s o c)
  (acp:set-config-option! s o (acp:config-choice-value c))
  (ask:message (string-append (acp:config-option-name o) ": " (%choice-text c))))

(define (%model who s)
  (or (acp:session-model s) (error who (string-append (%title s) " offers no model choice"))))

(define (%read-model s)
  (%read-choice "Model: " (%model 'acp-picker:select-model s)))

(commands:define-command (select-model [choice (%read-model (%current-session 'acp-picker:select-model))])
  "Sets the chat's model to CHOICE, one of the agent's model choices."
  (unless (acp:config-choice? choice)
    (assertion-violation 'acp-picker:select-model "not a choice" choice))
  (let ([s (%current-session 'acp-picker:select-model)])
    (%set-choice! s (%model 'acp-picker:select-model s) choice)))

(define (%read-option-and-choice s)
  (let ([o (%choose "Configuration option: "
             (%check-choices 'acp-picker:select-config-option
               (map (lambda (o) (cons (acp:config-option-name o) o)) (acp:session-config-options s))
               (string-append (%title s) " offers no configuration option"))
             choice-category #f)])
    (values o (%read-choice (string-append (acp:config-option-name o) ": ") o))))

(commands:define-command (select-config-option
                           [(option choice) (%read-option-and-choice (%current-session 'acp-picker:select-config-option))])
  "Sets OPTION, one of the chat's configuration options, to CHOICE, one of its choices."
  (unless (acp:config-option? option)
    (assertion-violation 'acp-picker:select-config-option "not a configuration option" option))
  (unless (acp:config-choice? choice)
    (assertion-violation 'acp-picker:select-config-option "not a choice" choice))
  (%set-choice! (%current-session 'acp-picker:select-config-option) option choice))

(define (%read-mode s)
  (let ([current (acp:session-mode s)])
    (%choose "Session mode: "
      (%check-choices 'acp-picker:select-mode
        (map (lambda (m) (cons (acp:mode-name m) m)) (acp:session-modes s))
        (string-append (%title s) " has no modes"))
      choice-category (and current (acp:mode-name current)))))

(commands:define-command (select-mode [mode (%read-mode (%current-session 'acp-picker:select-mode))])
  "Sets the chat's mode to MODE, one of the agent's modes."
  (unless (acp:mode? mode)
    (assertion-violation 'acp-picker:select-mode "not a mode" mode))
  (acp:set-mode! (%current-session 'acp-picker:select-mode) mode)
  (ask:message (string-append "Session mode: " (acp:mode-name mode))))

(define (%read-command s)
  (%choose "Command: "
    (%check-choices 'acp-picker:run-command
      (map (lambda (c) (cons (acp:slash-command-name c) c)) (acp:session-commands s))
      (string-append (%title s) " has no command"))
    command-category #f))

(commands:define-command (run-command [command (%read-command (%current-session 'acp-picker:run-command))])
  "Reads the arguments of COMMAND, one of the agent's commands, and sends it to the agent."
  (unless (acp:slash-command? command)
    (assertion-violation 'acp-picker:run-command "not one of the agent's commands" command))
  (let* ([s (%current-session 'acp-picker:run-command)] [name (acp:slash-command-name command)]
         [arguments (ask:line (string-append "Arguments for /" name " (empty for none): "))])
    (acp:send! s (if (string=? arguments "") (string-append "/" name) (string-append "/" name " " arguments)))))

(define (annotate-agent session)
  (lambda (name details)
    (list (cons faces:shadow (%join (acp:agent-command name) " ")))))

(define (annotate-session session)
  (lambda (saved details)
    (let ([updated (acp:saved-session-updated saved)])
      (list (cons faces:shadow (if updated (completion:age-text updated) ""))))))

(define (annotate-choice session)
  (lambda (v details)
    (let ([text (cond
                  [(acp:config-option? v) (acp:config-option-value-name v)]
                  [(acp:config-choice? v) (acp:config-choice-description v)]
                  [(acp:mode? v) (acp:mode-description v)]
                  [else #f])])
      (if text (list (cons faces:shadow (%first-line text))) '()))))

(define (annotate-command session)
  (lambda (c details)
    (list (cons faces:shadow (%first-line (acp:slash-command-description c))))))

(tables:set! completion:annotators agent-category annotate-agent)
(tables:set! completion:annotators session-category annotate-session)
(tables:set! completion:annotators choice-category annotate-choice)
(tables:set! completion:annotators command-category annotate-command)

(keys:bind! acp-chat:keymap "C-c C-r" resume)
(keys:bind! acp-chat:keymap "C-c C-m" select-model)
(keys:bind! acp-chat:keymap "C-c C-s" select-config-option)

(for-each (lambda (command) (tables:set! commands:command-modes command (list acp-chat:mode)))
  (list select-model select-config-option select-mode run-command))

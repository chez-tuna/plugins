#!tuna
(import (acp) (acp-chat) (chat) (acp-picker) (transient) (commands) (keys) (tables))

(define (%title)
  (let ([s (acp-chat:current-session)])
    (cond
      [(not s) "Agent"]
      [(acp:session-title s) => (lambda (title) (string-append (acp:agent-title (acp:session-agent s)) ": " title))]
      [else (string-append (acp:agent-title (acp:session-agent s)) " in " (acp:session-directory s))])))

(transient:define-menu menu "The ACP chat's menu."
  (title %title))

(define (%with-state description state)
  (lambda ()
    (let ([s (acp-chat:current-session)])
      (if s (string-append description " (" (state s) ")") description))))

(define (%model-name s)
  (let ([o (acp:session-model s)])
    (if o (acp:config-option-value-name o) "none")))

(define (%mode-name s)
  (let ([m (acp:session-mode s)]) (if m (acp:mode-name m) "none")))

(define (%command-count s) (number->string (length (acp:session-commands s))))

(define (%thinking-shown)
  (if (chat:thinking-shown?) "Finished thinking (shown)" "Finished thinking (folded)"))

(commands:define-command (show)
  "Shows the chat's menu."
  (unless (acp-chat:current-session)
    (error 'acp-menu:show "not in an agent chat"))
  (transient:show! menu))

(transient:add! menu "Session"
  (transient:command "n" "New" acp-chat:new-session)
  (transient:command "r" "Resume" acp-picker:resume)
  (transient:command "f" "Fork" chat:fork)
  (transient:command "R" "Restart the agent" chat:restart)
  (transient:command "Q" "Close the session and the chat" acp-chat:stop)
  (transient:command "e" "Events log" acp-chat:show-events))
(transient:add! menu "Agent"
  (transient:command "m" (%with-state "Model" %model-name) acp-picker:select-model)
  (transient:staying-command "a" (%with-state "Next mode" %mode-name) acp-chat:cycle-mode)
  (transient:command "M" "Mode" acp-picker:select-mode)
  (transient:command "c" "Configuration option" acp-picker:select-config-option)
  (transient:command "/" (%with-state "Command" %command-count) acp-picker:run-command))
(transient:add! menu "Display"
  (transient:staying-command "T" %thinking-shown chat:toggle-thinking)
  (transient:staying-command "o" "Fold or unfold every block" chat:toggle-all-blocks)
  (transient:command "y" "Copy the last reply" chat:copy-last-reply))

(keys:bind! acp-chat:keymap "C-c C-p" show)

(tables:set! chat:status-menus acp-chat:source show)

(tables:set! commands:command-modes show (list acp-chat:mode))

(import (tuna) (test) (test-user) (test-runner) (tables) (commands) (buffers) (views) (layout) (echo-area) (completion-list) (chat) (acp)
        (acp-chat) (acp-picker) (acp-test) (acp-test fake) (chat-test) (acp-chat-test) (acp-picker-test picking)
        (completion-test picking))

(define home (getenv "HOME"))

(define s (acp-chat-test:shown home))

(define (last-params method)
  (let ([found (acp-chat-test:requests s method)])
    (and (pair? found) (cdr (assoc "params" (car (last-pair found)))))))

(define (param method key) (let ([p (last-params method)]) (and p (cdr (assoc key p)))))

(define (raised thunk) (chat-test:raised (lambda () (views:call-with-view (chat-test:view) thunk))))

(define (said? message) (test-runner:wait-until (lambda () (equal? message (echo-area:current-message)))))

(test "C-c C-m reads the model's choices by name, the current first, with their descriptions, sets the one read and says it; the status shows it"
  (test-user:press! "C-c C-m")
  (check-equal? '(("Default") ("Haiku 5.5" (shadow . "Fastest"))) (acp-picker-test/picking:rows))
  (test-user:type! "hai")
  (acp-picker-test/picking:settled)
  (test-user:press! "RET")
  (said? "Model: Haiku 5.5")
  (check-equal? '("model" "haiku") (list (param "session/set_config_option" "configId") (param "session/set_config_option" "value")))
  (test-user:settle)
  (check-equal? "Fake · Haiku 5.5 · Manual · idle" (acp-chat-test:status))
  (test-user:press! "C-c C-m")
  (check-equal? '("Haiku 5.5" "Default") (acp-picker-test/picking:texts))
  (check-equal? '() (completion-test/picking:quit!)))

(test "C-c C-s reads a configuration option by name, with its current value, then one of its choices, the current first, sets it and says it"
  (test-user:press! "C-c C-s")
  (check-equal? '(("Model" (shadow . "Haiku 5.5")) ("Mode" (shadow . "Manual"))) (acp-picker-test/picking:rows))
  (test-user:press! "C-n RET")
  (check-equal? '("Manual" "Plan" "Auto") (acp-picker-test/picking:texts))
  (test-user:type! "Pla")
  (acp-picker-test/picking:settled)
  (test-user:press! "RET")
  (said? "Mode: Plan")
  (check-equal? '("mode" "plan") (list (param "session/set_config_option" "configId") (param "session/set_config_option" "value")))
  (check-equal? "plan" (acp:config-option-value (find (lambda (o) (equal? "mode" (acp:config-option-id o))) (acp:session-config-options s)))))

(test "acp-picker:select-mode reads a mode, the current first, with its description, sets it and says it"
  (test-user:press! "C-c a m")
  (check-equal? '(("Manual" (shadow . "Always ask")) ("Plan" (shadow . "Plan first")) ("Auto")) (acp-picker-test/picking:rows))
  (test-user:type! "Auto")
  (acp-picker-test/picking:settled)
  (test-user:press! "RET")
  (said? "Session mode: Auto")
  (check-equal? "auto" (param "session/set_mode" "modeId"))
  (check-equal? "auto" (acp:mode-id (acp:session-mode s)))
  (test-user:press! "C-c a m")
  (check-equal? '("Auto" "Manual" "Plan") (acp-picker-test/picking:texts))
  (check-equal? '() (completion-test/picking:quit!)))

(test "acp-picker:run-command reads one of the agent's commands with the first line of its description, then its arguments, and sends it"
  (test-user:press! "C-c a c")
  (check-equal? '(("compact" (shadow . "Compact the session")) ("review" (shadow . "Review the changes"))) (acp-picker-test/picking:rows))
  (test-user:type! "rev")
  (acp-picker-test/picking:settled)
  (test-user:press! "RET")
  (check-equal? "Arguments for /review (empty for none): " (acp-chat-test:minibuffer-text))
  (test-user:type! "the parser")
  (test-user:press! "RET")
  (acp-test:idle s)
  (test-runner:wait-until (lambda () (member '(user "/review the parser") (acp-test:transcript s))))
  (test-user:press! "C-c a c")
  (acp-picker-test/picking:settled)
  (test-user:press! "RET")
  (check-equal? "Arguments for /compact (empty for none): " (acp-chat-test:minibuffer-text))
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (member '(user "/compact") (acp-test:transcript s))))
  (acp-test:idle s))

(test "a session that offers no choice yet refuses to read one"
  (acp-chat-test:define-agent! 'slow "Slow" '("ACP_FAKE_START_GATE" . "picked"))
  (let ([slow (acp:start 'slow home)])
    (chat:show! slow)
    (check-equal? '("Slow offers no model choice") (chat-test:press! "C-c C-m"))
    (check-equal? '("Slow offers no configuration option") (chat-test:press! "C-c C-s"))
    (check-equal? '("Slow has no modes") (chat-test:press! "C-c a m"))
    (check-equal? '("Slow has no command") (chat-test:press! "C-c a c"))
    (acp-test/fake:open-gate! "picked")
    (acp-test:idle slow)
    (acp:close! slow)
    (chat:show! s)))

(test "the commands that act on a chat refuse outside one, and each checks what code passes it"
  (layout:switch-to-buffer (buffers:make "elsewhere" ""))
  (check-equal? '("not in an agent chat") (chat-test:press! "C-c a m"))
  (check-equal? '("not in an agent chat") (chat-test:press! "C-c a c"))
  (chat:show! s)
  (let ([model (acp:session-model s)])
    (check-equal? "not a choice" (raised (lambda () (acp-picker:select-model "haiku"))))
    (check-equal? "not a configuration option" (raised (lambda () (acp-picker:select-config-option "model" (car (acp:config-option-choices model))))))
    (check-equal? "not a choice" (raised (lambda () (acp-picker:select-config-option model "haiku")))))
  (check-equal? "not a mode" (raised (lambda () (acp-picker:select-mode "plan"))))
  (check-equal? "not one of the agent's commands" (raised (lambda () (acp-picker:run-command "review")))))

(test "the commands that act on one chat are marked for acp-chat's mode, so M-x offers them only in a chat; start and resume work anywhere"
  (check-equal? '(#f #f #t #t #t #t)
    (map (lambda (c) (and (memq 'acp-chat:mode (or (tables:ref commands:command-modes c #f) '())) #t))
         (list acp-picker:start acp-picker:resume acp-picker:select-model acp-picker:select-config-option acp-picker:select-mode
               acp-picker:run-command))))

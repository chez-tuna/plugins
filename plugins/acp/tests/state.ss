(import (tuna) (test) (test-runner) (tables) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define s (acp-test:started (getenv "HOME")))

(test "a session has the agent's modes, configuration options with choices, and commands"
  (check-equal? '(("default" "Manual" "Always ask") ("plan" "Plan" "Plan first") ("auto" "Auto" #f))
    (map (lambda (m) (list (acp:mode-id m) (acp:mode-name m) (acp:mode-description m))) (acp:session-modes s)))
  (check-equal? "default" (acp:mode-id (acp:session-mode s)))
  (check-equal? '(("model" "Model" "default") ("mode" "Mode" "default"))
    (map (lambda (o) (list (acp:config-option-id o) (acp:config-option-name o) (acp:config-option-value o)))
         (acp:session-config-options s)))
  (check-equal? '(("default" "Default" #f) ("haiku" "Haiku 5.5" "Fastest"))
    (map (lambda (c) (list (acp:config-choice-value c) (acp:config-choice-name c) (acp:config-choice-description c)))
         (acp:config-option-choices (acp:session-model s))))
  (test-runner:wait-until (lambda () (pair? (acp:session-commands s))))
  (check-equal? '(("compact" "Compact the session") ("review" "Review the changes"))
    (map (lambda (c) (list (acp:slash-command-name c) (acp:slash-command-description c))) (acp:session-commands s)))
  (check (acp:session-takes-prompts? s))
  (check (acp:session-steers? s)))

(test "acp:agent-title gives an agent's title by its name"
  (check-equal? "Fake" (acp:agent-title 'fake))
  (check-equal? "Claude" (acp:agent-title acp:claude))
  (check-raises assertion-violation? (acp:agent-title 'nobody)))

(test "acp:agent-command gives an agent's command by its name"
  (check-equal? '("claude-agent-acp") (acp:agent-command acp:claude))
  (check-equal? (acp-test/fake:command) (acp:agent-command 'fake))
  (check-raises assertion-violation? (acp:agent-command 'nobody)))

(test "acp:config-option-choice gives the choice an option is set to"
  (let ([model (acp:session-model s)])
    (check-equal? "Default" (acp:config-choice-name (acp:config-option-choice model)))
    (acp:set-config-option! s model "haiku")
    (check-equal? "Haiku 5.5" (acp:config-choice-name (acp:config-option-choice (acp:session-model s))))
    (acp:set-config-option! s (acp:session-model s) "default")
    (check-raises assertion-violation? (acp:config-option-choice "model"))))

(test "acp:config-option-value-name gives the name of the choice in effect, else the value the agent gave"
  (check-equal? "Default" (acp:config-option-value-name (acp:session-model s)))
  (mkdir (string-append (getenv "HOME") "/opus"))
  (tables:set! acp:agents 'opus (acp:agent "Opus" (acp-test/fake:command) [config-options '(("model" . "opus"))]))
  (let ([opus (acp:start 'opus (string-append (getenv "HOME") "/opus"))])
    (acp-test:idle opus)
    (check-equal? '("opus" #f "opus")
      (let ([model (acp:session-model opus)])
        (list (acp:config-option-value model) (acp:config-option-choice model) (acp:config-option-value-name model))))
    (acp:close! opus))
  (check-raises assertion-violation? (acp:config-option-value-name "model")))

(test "the agent's plan, usage, title and mode reach the session"
  (acp-test:turn! s "(plan (\"Read\" \"completed\") (\"Edit\" \"in_progress\")) (usage 25284 1000000 0.41) (title \"Notes\") (mode \"plan\")")
  (check-equal? '(("Read" completed) ("Edit" in-progress))
    (map (lambda (e) (list (acp:plan-entry-text e) (acp:plan-entry-status e))) (acp:session-plan s)))
  (let ([u (acp:session-usage s)])
    (check-equal? '(25284 1000000 0.41) (list (acp:usage-used u) (acp:usage-size u) (acp:usage-cost u))))
  (check-equal? "Notes" (acp:session-title s))
  (check-equal? "plan" (acp:mode-id (acp:session-mode s))))

(test "acp:set-mode! sets the mode; acp:saved-sessions lists the folder's sessions"
  (acp:set-mode! s (caddr (acp:session-modes s)))
  (check-equal? "auto" (acp:mode-id (acp:session-mode s)))
  (let ([saved (acp:saved-sessions 'fake (getenv "HOME"))])
    (check-equal? (list (list (acp:session-id s) "Notes")) (map (lambda (v) (list (acp:saved-session-id v) (acp:saved-session-title v))) saved))
    (check (time? (acp:saved-session-updated (car saved))))))

(test "a text sent while a turn runs goes to the agent at once and waits in the queue until the prompt before it is answered, then shows as your message"
  (acp:send! s "(say \"m1\" \"First\") (gate \"queued\")")
  (test-runner:wait-until (lambda () (member '(reply "First") (acp-test:transcript s))))
  (acp:send! s "(say \"m2\" \"Second\")")
  (check-equal? '(("(say \"m2\" \"Second\")") ()) (call-with-values (lambda () (acp:session-queue s)) list))
  (acp-test/fake:open-gate! "queued")
  (acp-test:idle s)
  (check-equal? '((reply "First") (user "(say \"m2\" \"Second\")") (reply "Second")) (list-tail (acp-test:transcript s) 2))
  (check-equal? '(() ()) (call-with-values (lambda () (acp:session-queue s)) list)))

(test "acp:send-now! steers a running turn, and with none running sends the text as a prompt"
  (acp:send! s "(say \"m3\" \"Long\") (gate \"steered\") (say \"m3\" \" never\")")
  (test-runner:wait-until (lambda () (member '(reply "Long") (acp-test:transcript s))))
  (acp:send-now! s "(say \"m4\" \"Steered\")")
  (acp-test:idle s)
  (check-equal? '((reply "Long") (user "(say \"m4\" \"Steered\")") (reply "Steered")) (list-tail (acp-test:transcript s) 6))
  (acp:send-now! s "(say \"m5\" \"Idle\")")
  (acp-test:idle s)
  (check-equal? '((user "(say \"m5\" \"Idle\")") (reply "Idle")) (list-tail (acp-test:transcript s) 9)))

(test "acp:fork! starts a session holding a copy of the conversation, on the same agent"
  (let ([copy (acp:fork! s)])
    (check (not (equal? (acp:session-id s) (acp:session-id copy))))
    (check-equal? (acp-test:transcript s) (acp-test:transcript copy))
    (check-equal? 'idle (acp:session-activity copy))
    (check-equal? (acp-test:agent-pid s) (acp-test:agent-pid copy))))

(test "acp:send-now! refuses while the session starts"
  (let ([starting (acp:start 'fake (getenv "HOME"))])
    (check-equal? 'starting (acp:session-activity starting))
    (check-equal? '(refused "Fake is starting")
      (guard (c [(acp:refused? c) (list 'refused (condition-message c))]) (acp:send-now! starting "now")))))

(test "acp:session-working? holds while a turn runs"
  (check-equal? #f (acp:session-working? s))
  (acp:send! s "(gate \"working\")")
  (check-equal? #t (acp:session-working? s))
  (acp-test/fake:open-gate! "working")
  (acp-test:idle s)
  (check-equal? #f (acp:session-working? s)))

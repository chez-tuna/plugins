(import (tuna) (test) (test-user) (test-runner) (tables) (commands) (buffers) (views) (layout) (echo-area) (kill-ring) (chat)
        (transient) (acp) (acp-chat) (acp-picker) (acp-menu) (acp-test) (acp-test fake) (chat-test) (acp-chat-test)
        (acp-picker-test picking) (transient-test) (acp-menu-test menus) (completion-test picking))

(define home (getenv "HOME"))

(layout:switch-to-buffer (buffers:make "notes" "one\n"))

(test "the menu is the chat's: C-c C-p is a key of ACP chats, and the command is refused outside one"
  (check-equal? '("C-c C-p is undefined") (chat-test:press! "C-c C-p"))
  (check-equal? '("not in an agent chat") (chat-test:reports-during (lambda () (chat-test:run! acp-menu:show))))
  (check (memq 'acp-chat:mode (tables:ref commands:command-modes acp-menu:show '()))))

(define s (acp-chat-test:shown home))

(test "C-c C-p shows the session, agent and display commands, the session's model, mode and command count in their descriptions, titled with the agent and folder; C-g closes it"
  (test-user:press! "C-c C-p")
  (check-equal? (list (string-append "Fake in " home)
                      '("Session" ("n" "New") ("r" "Resume") ("f" "Fork") ("R" "Restart the agent") ("Q" "Close the session and the chat")
                        ("e" "Events log"))
                      '("Agent" ("m" "Model (Default)") ("a" "Next mode (Manual)") ("M" "Mode") ("c" "Configuration option")
                        ("/" "Command (2)"))
                      '("Display" ("T" "Finished thinking (folded)") ("o" "Fold or unfold every block") ("y" "Copy the last reply")))
                (transient-test:menu))
  (test-user:press! "C-g")
  (check-equal? #f (transient-test:menu)))

(test "the menu's title is the agent's and the session's title once the agent names the session"
  (acp-test:turn! s "(title \"Parser\") (say \"r1\" \"Named\")")
  (test-user:press! "C-c C-p")
  (check-equal? "Fake: Parser" (car (transient-test:menu)))
  (test-user:press! "C-g"))

(test "a click on the chat's status segment, marked clickable, shows the menu"
  (let ([segment (find (lambda (el) (equal? (test-user:element-text el) (chat:show-status (layout:selected-view))))
                       (test-user:elements (test-user:screen) "status-line-segment"))])
    (let ([mark (test-user:element-attribute segment "data-keymap")])
      (check (string=? " clickable" (substring mark (- (string-length mark) 10) (string-length mark)))))
    (test-user:click-element! segment))
  (check-equal? "Fake: Parser" (car (transient-test:menu)))
  (test-user:press! "C-g")
  (check-equal? #f (transient-test:menu)))

(test "a, T and o stay in the menu, which shows the new state"
  (test-user:press! "C-c C-p a")
  (test-runner:wait-until (lambda () (equal? "Session mode: Plan" (echo-area:current-message))))
  (check-equal? "plan" (acp:mode-id (acp:session-mode s)))
  ;; The menu shows the new state at a redraw that may come in a batch
  ;; after the one that said the message.
  (test-runner:wait-until (lambda () (equal? '("a" "Next mode (Plan)") (assoc "a" (cdr (acp-menu-test/menus:group "Agent"))))))
  (test-user:press! "T")
  (check-equal? '(#t "Finished thinking is shown") (list (chat:thinking-shown?) (echo-area:current-message)))
  (test-runner:wait-until (lambda () (equal? '("T" "Finished thinking (shown)") (assoc "T" (cdr (acp-menu-test/menus:group "Display"))))))
  (test-user:press! "T o")
  (check (pair? (transient-test:menu)))
  (test-user:press! "C-g")
  (check-equal? #f (transient-test:menu)))

(define (closes-and-reads keys)
  (test-user:press! keys)
  (test-runner:wait-until completion-test/picking:session)
  (check-equal? #f (transient-test:menu))
  (let ([texts (acp-picker-test/picking:texts)])
    (check-equal? '() (completion-test/picking:quit!))
    texts))

(test "m, M, c, / and r close the menu, then read with acp-picker in the chat"
  (check-equal? '("Default" "Haiku 5.5") (closes-and-reads "C-c C-p m"))
  (check-equal? '("Plan" "Manual" "Auto") (closes-and-reads "C-c C-p M"))
  (check-equal? '("Model" "Mode") (closes-and-reads "C-c C-p c"))
  (check-equal? '("compact" "review") (closes-and-reads "C-c C-p /"))
  (check-equal? (list "Parser") (closes-and-reads "C-c C-p r")))

(test "y, e and R close the menu, then run in the chat"
  (test-user:press! "C-c C-p y")
  (check-equal? #f (transient-test:menu))
  (check-equal? "Named" (kill-ring:text (kill-ring:current)))
  (test-user:press! "C-c C-p e")
  (check-equal? #f (transient-test:menu))
  (check (exists (lambda (v) (equal? "*Fake events*" (buffers:name (views:buffer v)))) (layout:views)))
  (layout:reset-layout)
  (chat:show! s)
  (check-equal? '("Fake is running") (chat-test:press! "C-c C-p R"))
  (check-equal? #f (transient-test:menu)))

(test "f closes the menu and forks before your last message"
  (acp-test:turn! s "(say \"r2\" \"Second\")")
  (test-user:press! "C-c C-p f")
  (test-runner:wait-until (lambda () (not (eq? s (chat-test:current)))))
  (let ([copy (chat-test:current)])
    (check-equal? #f (transient-test:menu))
    (check-equal? "(say \"r2\" \"Second\")" (chat-test:prompt-text copy))
    (buffers:kill! (chat:buffer copy))
    (chat:show! s)))

(test "n closes the menu and goes on in a new session in the chat's buffer; Q closes the session and the chat"
  (let ([b (chat:buffer s)])
    (test-user:press! "C-c C-p n")
    (test-runner:wait-until (lambda () (not (eq? s (chat-test:current)))))
    (check-equal? #f (transient-test:menu))
    (check-equal? #f (memq s (acp:sessions)))
    (let ([fresh (chat-test:current)])
      (check (eq? b (chat:buffer fresh)))
      (acp-test:idle fresh)
      (test-user:press! "C-c C-p Q")
      (test-runner:wait-until (lambda () (not (buffers:live? b))))
      (check-equal? '() (acp:sessions)))))

(test "an entry added with transient:add! shows in the menu"
  (let ([s (acp-chat-test:shown home)])
    (transient:add! acp-menu:menu "Mine" (transient:command "z" "Fold all" chat:toggle-all-blocks))
    (test-user:press! "C-c C-p")
    (check-equal? '("Mine" ("z" "Fold all")) (acp-menu-test/menus:group "Mine"))
    (test-user:press! "C-g")
    (acp:close! s)))

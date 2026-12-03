(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (buffers) (views) (layout) (files) (projects) (modes) (chat)
        (acp) (acp-chat) (acp-test) (acp-test fake) (chat-test) (acp-chat-test))

(define home (getenv "HOME"))

(define project (string-append home "/src/tuna/"))

(for-each (lambda (f) (mkdir (string-append home "/" f))) '("src" "src/tuna"))

(call-with-output-file (string-append project "a.txt") (lambda (p) (put-string p "one\ntwo\n")))

(call-with-output-file (string-append project ".project") (lambda (p) (void)))

(options:set! projects:extra-root-markers '(".project"))

(define file-buffer (files:visit (string-append project "a.txt")))

(define activities '())

(hooks:add! acp:activity-changed (lambda (s old new) (set! activities (cons (list old new) activities))))

(define (current-buffer) (views:buffer (chat-test:view)))

(layout:switch-to-buffer file-buffer)

(test "acp-chat:open in a file buffer of a project with no ACP chat starts a session of acp-chat:agent in the project, its chat shown in the selected view, point in the prompt; the session goes from starting to idle"
  (test-user:press! "C-c a a")
  (let ([s (car (acp:sessions))])
    (check-equal? (list project 'fake) (list (acp:session-directory s) (acp:session-agent s)))
    (check-equal? "*fake: tuna*" (buffers:name (current-buffer)))
    (check (eq? s (chat-test:current)))
    (check-equal? 'acp-chat:mode (modes:major-mode (current-buffer)))
    (check (modes:derived? (modes:major-mode (current-buffer)) chat:mode))
    (check-equal? (chat:prompt-end s) (views:point (chat-test:view)))
    (acp-test:idle s)
    (check-equal? '((starting idle)) (reverse activities))))

(define s (car (acp:sessions)))

(test "acp-chat:open from a buffer of a project with an ACP chat shows that chat, starts no session and adds nothing to the prompt"
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-c a a")
  (check (eq? (chat:buffer s) (current-buffer)))
  (check-equal? 1 (length (acp:sessions)))
  (check-equal? "" (chat-test:prompt-text s)))

(test "with C-u, acp-chat:open always starts a new chat"
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-u C-c a a")
  (check-equal? 2 (length (acp:sessions)))
  (check-equal? "*fake: tuna*<2>" (buffers:name (current-buffer)))
  (acp-test:idle (cadr (acp:sessions)))
  (acp:close! (cadr (acp:sessions))))

(test "text sent while the session starts waits in the queue as a follow-up, and goes to the agent once the session is made"
  (acp-chat-test:define-agent! 'slow "Slow" '("ACP_FAKE_START_GATE" . "start"))
  (options:set! acp-chat:agent 'slow)
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-u C-c a a")
  (let ([slow (chat-test:current)])
    (check-equal? 'starting (acp:session-activity slow))
    (test-user:type! "(say \"m1\" \"Hello\")")
    (test-user:press! "RET")
    (test-user:settle)
    (check-equal? '("Follow-up (say \"m1\" \"Hello\")") (acp-chat-test:texts "chat-queued"))
    (check-equal? "" (chat-test:prompt-text slow))
    (acp-test/fake:open-gate! "start")
    (test-runner:wait-until (lambda () (member '(reply "Hello") (acp-test:transcript slow))))
    (acp-test:idle slow)
    (test-user:settle)
    (check-equal? '() (acp-chat-test:texts "chat-queued"))
    (check-equal? '("Hello") (acp-chat-test:texts "chat-reply"))
    (acp:close! slow))
  (options:set! acp-chat:agent 'fake))

(test "an agent whose program is not found leaves its chat a notice naming the command and acp:agents, and the session exited"
  (tables:set! acp:agents 'missing (acp:agent "Missing" '("/nonexistent/acp-agent")))
  (options:set! acp-chat:agent 'missing)
  (layout:switch-to-buffer file-buffer)
  (test-runner:reports-during (lambda () (test-user:press! "C-u C-c a a")) 1)
  (let ([missing (chat-test:current)])
    (test-runner:wait-until (lambda () (eq? 'exited (acp:session-activity missing))))
    (test-user:settle)
    (let ([text (cadr (car (acp-chat-test:notices)))] [tail "Its command is (\"/nonexistent/acp-agent\"), in acp:agents."])
      (check-equal? tail (substring text (- (string-length text) (string-length tail)) (string-length text))))
    (check-equal? '() (acp-chat-test:elements "ui-button"))
    (check-equal? "Missing · exited" (acp-chat-test:status))
    (acp:close! missing))
  (options:set! acp-chat:agent 'fake))

(test "an agent that is not logged in gives its chat a notice with its own login text and the status logged out; the session still starts"
  (acp-chat-test:define-agent! 'out "Out" '("ACP_FAKE_LOGIN" . "unauthenticated"))
  (options:set! acp-chat:agent 'out)
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-u C-c a a")
  (let ([out (chat-test:current)])
    (acp-test:idle out)
    (test-user:settle)
    (check-equal? '(("warning" "Out is not logged in: Run 'fake /login' in the terminal")) (acp-chat-test:notices))
    (check-equal? "Out · Default · Manual · logged out" (acp-chat-test:status)))
  (options:set! acp-chat:agent 'fake))

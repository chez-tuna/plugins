(import (tuna) (test) (test-runner) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define (user-messages s) (filter acp:user-message? (acp:session-transcript s)))

(define (fork-requests s)
  (filter (lambda (m) (equal? "session/fork" (cdr (assoc "method" m))))
          (filter (lambda (m) (assoc "method" m)) (acp-test/fake:received (acp-test:agent-pid s)))))

(define (cursor-of request) (cdr (assoc "cursorId" (cdr (assoc "params" request)))))

(define (refusal thunk)
  (guard (c [(acp:refused? c) (condition-message c)])
    (thunk)
    'nothing))

(define s (acp-test:started (getenv "HOME")))

(test "acp asks the agent for session cursors"
  (let ([initialize (car (acp-test/fake:received (acp-test:agent-pid s)))])
    (check-equal? '(("cursors"))
      (cdr (assoc "session" (cdr (assoc "clientCapabilities" (cdr (assoc "params" initialize)))))))))

(test "acp:fork! at your message starts a session holding the conversation before it, through the cursor the agent gave that message"
  (acp-test:turn! s "(say \"m1\" \"First\")")
  (acp-test:turn! s "(say \"m2\" \"Second\")")
  (acp-test:turn! s "(say \"m3\" \"Third\")")
  (let ([copy (acp:fork! s (cadr (user-messages s)))])
    (check-equal? '((user "(say \"m1\" \"First\")") (reply "First")) (acp-test:transcript copy))
    (check-equal? 'idle (acp:session-activity copy))
    (check-equal? (list (string-append "before:" (cadr (acp-test/fake:user-message-ids (acp:session-id s)))))
      (map cursor-of (fork-requests s)))))

(test "a text sent while a turn runs gets its cursor too"
  (acp:send! s "(say \"m4\" \"Fourth\") (gate \"queued\")")
  (test-runner:wait-until (lambda () (member '(reply "Fourth") (acp-test:transcript s))))
  (acp:send! s "(say \"m5\" \"Fifth\")")
  (acp-test/fake:open-gate! "queued")
  (acp-test:idle s)
  (let ([copy (acp:fork! s (list-ref (user-messages s) 4))])
    (check-equal? '(reply "Fourth") (car (reverse (acp-test:transcript copy))))
    (check-equal? 8 (length (acp-test:transcript copy)))))

(test "a loaded session's replay gives each of your messages after the first its cursor"
  (let ([id (acp:session-id s)])
    (acp:close! s)
    (let ([loaded (acp:start 'fake (getenv "HOME") id)])
      (acp-test:idle loaded)
      (let ([copy (acp:fork! loaded (caddr (user-messages loaded)))])
        (check-equal? '((user "(say \"m1\" \"First\")") (reply "First") (user "(say \"m2\" \"Second\")") (reply "Second"))
          (acp-test:transcript copy)))
      (acp:close! loaded))))

(test "a steered text gets no cursor, so a cursor that follows it goes to the newest of your prompts after its anchor"
  (let ([s (acp-test:started (getenv "HOME"))])
    (acp-test:turn! s "(say \"k1\" \"One\")")
    (acp-test:turn! s "(say \"k2\" \"Two\")")
    (acp:send! s "(say \"k3\" \"Long\") (gate \"never\")")
    (test-runner:wait-until (lambda () (member '(reply "Long") (acp-test:transcript s))))
    (acp:send-now! s "(gate \"never\")")
    (test-runner:wait-until (lambda () (= 4 (length (user-messages s)))))
    (acp-test:outcome (acp-test:in-task (lambda () (acp:cancel! s))))
    (acp-test:turn! s "(say \"k4\" \"Four\")")
    (check-equal? "Fake cannot fork before this message" (refusal (lambda () (acp:fork! s (list-ref (user-messages s) 3)))))
    (let ([copy (acp:fork! s (list-ref (user-messages s) 4))])
      (check-equal? (list-head (acp-test:transcript s) 8) (acp-test:transcript copy)))))

(test "acp:fork! at a session's first message starts a new session, with the configuration options set in the old one, and takes only a message of the session's own"
  (let ([fresh (acp-test:started (getenv "HOME"))] [other (acp-test:started (getenv "HOME"))])
    (acp:set-config-option! fresh (acp:session-model fresh) "haiku")
    (acp-test:turn! fresh "(say \"m6\" \"Only\")")
    (let ([copy (acp:fork! fresh (car (user-messages fresh)))])
      (acp-test:idle copy)
      (check-equal? '() (acp-test:transcript copy))
      (check-equal? "haiku" (acp:config-option-value (acp:session-model copy)))
      (check (not (equal? (acp:session-id fresh) (acp:session-id copy)))))
    (check-raises assertion-violation? (acp:fork! other (car (user-messages fresh))))
    (check-raises assertion-violation? (acp:fork! fresh (cadr (acp:session-transcript fresh))))))

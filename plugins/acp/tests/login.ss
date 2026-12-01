(import (tuna) (test) (test-runner) (hooks) (acp) (acp-test))

(acp-test:use-fake! '("ACP_FAKE_LOGIN" . "unauthenticated"))

(define changes '())

(hooks:add! acp:session-changed (lambda (s) (set! changes (cons s changes))))

(test "acp:agent-login is unknown until the agent says"
  (check-equal? (acp:login unknown) (acp:agent-login 'fake)))

(define first (acp-test:started (getenv "HOME")))

(define second (acp-test:started (getenv "HOME")))

(test "an agent that says it is not logged in is logged-out, and each of its sessions gets a notice with the agent's login text"
  (check-equal? (acp:login logged-out) (acp:agent-login 'fake))
  (check-equal? '((notice warning "Fake is not logged in: Run 'fake /login' in the terminal")) (acp-test:transcript first))
  (check-equal? '((notice warning "Fake is not logged in: Run 'fake /login' in the terminal")) (acp-test:transcript second)))

(test "a change of login makes acp:agent-login answer it and runs acp:session-changed once for each of the agent's sessions"
  (set! changes '())
  (acp:send! first "(login \"authenticated\") (gate \"login\")")
  (test-runner:wait-until (lambda () (eq? (acp:agent-login 'fake) (acp:login logged-in))))
  (check-equal? 1 (length (filter (lambda (s) (eq? s second)) changes)))
  (check-equal? 2 (length (filter (lambda (s) (eq? s first)) changes))))

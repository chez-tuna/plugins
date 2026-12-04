(import (test) (test-runner) (acp-test fake))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (acp-chat))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "a quit ends the agent and its children though a turn runs; the next start opens the chat again on its session, its unsent prompt kept"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (passes "restart/first.ss" home)
    (let* ([agents (acp-test/fake:started home)]
           [children (map cdr (acp-test/fake:children (car agents) home))])
      (check-equal? '(1 1) (list (length agents) (length children)))
      (check (acp-test/fake:ended-within? (append agents children) 2)))
    (passes "restart/second.ss" home)))

(import (tuna) (test) (test-runner) (options) (ask) (commands) (files) (processes) (jsonrpc) (acp) (acp-test) (acp-test fake))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "a quit ends the agent and its children with their process group, though a turn runs; the next start opens the session again on a new agent"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (passes "quitting/first.ss" home)
    (let* ([agents (acp-test/fake:started home)]
           [children (map cdr (acp-test/fake:children (car agents) home))])
      (check-equal? '(1 1) (list (length agents) (length children)))
      (check (acp-test/fake:ended-within? (append agents children) 2)))
    (passes "quitting/second.ss" home)))

(define asked '())

(define (refusing question)
  (set! asked (cons question asked))
  #f)

(define (questions-at-exit)
  (set! asked '())
  (commands:run files:save-buffers-kill-tuna)
  (reverse asked))

(options:set! files:confirm-exit? #t)
(options:set! ask:yes-or-no-reader refusing)
(options:set! ask:y-or-n-reader refusing)

(acp-test:use-fake!)

(define s (acp-test:started (getenv "HOME")))

(test "C-x C-c does not ask about an idle session's agent, since the session opens again after a restart, and asks while a turn runs"
  (let ([process (jsonrpc:connection-process (acp:session-connection s))])
    (check-equal? #f (processes:query-on-exit? process))
    (check-equal? '("Really exit Tuna? ") (questions-at-exit))
    (acp:send! s "(say \"m1\" \"Working\") (gate \"asked\")")
    (test-runner:wait-until (lambda () (member '(reply "Working") (acp-test:transcript s))))
    (check-equal? #t (processes:query-on-exit? process))
    (check-equal? '("Active processes exist; kill them and exit anyway? ") (questions-at-exit))
    (acp-test/fake:open-gate! "asked")
    (acp-test:idle s)
    (check-equal? #f (processes:query-on-exit? process))
    (check-equal? '("Really exit Tuna? ") (questions-at-exit))))

(test "closing a working session while another of the agent's sessions is idle stops the question at quit"
  (let* ([other (acp-test:started (getenv "HOME"))] [process (jsonrpc:connection-process (acp:session-connection other))])
    (acp:send! s "(say \"m2\" \"Busy\") (gate \"closed\")")
    (test-runner:wait-until (lambda () (member '(reply "Busy") (acp-test:transcript s))))
    (check-equal? #t (processes:query-on-exit? process))
    (acp:close! s)
    (check-equal? 'idle (acp:session-activity other))
    (check-equal? #f (processes:query-on-exit? process))
    (check-equal? '("Really exit Tuna? ") (questions-at-exit))))

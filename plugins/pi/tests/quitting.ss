(import (tuna) (test) (test-runner) (options) (ask) (commands) (processes) (files) (pi) (test-pi) (pi-test))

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

(define chat (pi-test:started (getenv "HOME")))

(test "C-x C-c does not ask about an idle chat's Pi, since the chat reopens on its session after a restart"
  (check-equal? #f (processes:query-on-exit? (pi:chat-process chat)))
  (check-equal? '("Really exit Tuna? ") (questions-at-exit)))

(test "C-x C-c asks while Pi replies, and stops asking once Pi settles"
  (let ([f (pi-test:fake chat)])
    (test-pi:say! f (test-pi:event "agent_start"))
    (test-runner:wait-until (lambda () (pi:chat-working? chat)))
    (check-equal? #t (processes:query-on-exit? (pi:chat-process chat)))
    (check-equal? '("Active processes exist; kill them and exit anyway? ") (questions-at-exit))
    (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
    (pi-test:idle chat)
    (check-equal? '("Really exit Tuna? ") (questions-at-exit))))

(test "a restarted chat's new Pi does not ask while the chat is idle"
  (let ([old (pi:chat-process chat)])
    (pi:restart! chat)
    (pi-test:answered (pi-test:fake chat) 5)
    (check (not (eq? old (pi:chat-process chat))))
    (check-equal? #f (processes:query-on-exit? (pi:chat-process chat)))
    (check-equal? '("Really exit Tuna? ") (questions-at-exit))))

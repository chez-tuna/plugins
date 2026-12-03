(import (tuna) (test) (test-runner) (hooks) (options) (ask) (commands) (buffers) (processes) (files) (ending))

(define asked '())

(define (answering . replies)
  (lambda (question)
    (set! asked (cons question asked))
    (let ([reply (car replies)])
      (set! replies (cdr replies))
      reply)))

(define (questions-at-exit)
  (set! asked '())
  (commands:run ending:exit-tuna)
  (reverse asked))

;; Each case refuses the last question, so Tuna stays for the next.
(options:set! ending:confirm-exit? #t)

(define (ignore-output bytes end) (void))

(define sleeper (processes:start "sleep" '("600") ignore-output))

(test "C-x C-c asks before it ends a running process, as Emacs does, and then does not ask ending:confirm-exit?'s question"
  (check-equal? #t (processes:confirm-kill?))
  (check-equal? #t (processes:query-on-exit? sleeper))
  (options:set! ask:yes-or-no-reader (answering #f))
  (check-equal? '("Active processes exist; kill them and exit anyway? ") (questions-at-exit)))

(test "ending:restart-tuna asks with restart for the verb"
  (options:set! ask:yes-or-no-reader (answering #f))
  (set! asked '())
  (commands:run ending:restart-tuna)
  (check-equal? '("Active processes exist; kill them and restart anyway? ") asked))

;; processes loads before files here, so the order of the questions comes
;; from their depths, not from the order the plugins loaded in.
(test "with a modified file buffer too, it asks about the buffers first, then about the processes"
  (let ([path (string-append (getenv "HOME") "/kept.txt")])
    (call-with-output-file path (lambda (p) (put-string p "kept\n")) 'replace)
    (let ([kept (files:visit path)])
      (buffers:replace! kept 1 1 "edited ")
      (options:set! ask:yes-or-no-reader (answering #t #f))
      (check-equal? '("Modified buffers exist; exit anyway? " "Active processes exist; kill them and exit anyway? ")
        (questions-at-exit))
      (files:not-modified kept))))

(define (unsent-question verb) (format "A message is unsent; ~a anyway? " verb))

(test "an entry added at the default depth is asked after the buffers and the processes, as Emacs runs kill-emacs-query-functions after both"
  (let ([path (string-append (getenv "HOME") "/unsent.txt")])
    (call-with-output-file path (lambda (p) (put-string p "unsent\n")) 'replace)
    (let ([unsent (files:visit path)])
      (buffers:replace! unsent 1 1 "edited ")
      (hooks:add! ending:questions unsent-question)
      (options:set! ask:yes-or-no-reader (answering #t #t #f))
      (check-equal? '("Modified buffers exist; exit anyway? " "Active processes exist; kill them and exit anyway? "
                      "A message is unsent; exit anyway? ")
        (questions-at-exit))
      (hooks:remove! ending:questions unsent-question)
      (files:not-modified unsent))))

(test "it does not ask about a process whose processes:query-on-exit? is off, one started with query-on-exit #f or one that has ended"
  (processes:set-query-on-exit! sleeper #f)
  (let ([quiet (processes:start "sleep" '("600") ignore-output (lambda (status) (void)) (processes:options [query-on-exit #f]))]
        [ended (processes:start "true" '() ignore-output)])
    (test-runner:wait-until (lambda () (processes:status ended)))
    (check-equal? #f (processes:query-on-exit? quiet))
    (options:set! ask:y-or-n-reader (answering #f))
    (check-equal? '("Really exit Tuna? ") (questions-at-exit))
    (processes:stop! quiet))
  (processes:set-query-on-exit! sleeper #t))

(test "with processes:confirm-kill? off it does not ask about processes"
  (options:set! processes:confirm-kill? #f)
  (options:set! ask:y-or-n-reader (answering #f))
  (check-equal? '("Really exit Tuna? ") (questions-at-exit))
  (options:unset! processes:confirm-kill?))

(import (tuna) (test) (test-runner) (options) (ask) (commands) (buffers) (processes) (files) (files-test))

(define asked '())

(define (answering . replies)
  (lambda (question)
    (set! asked (cons question asked))
    (let ([reply (car replies)])
      (set! replies (cdr replies))
      reply)))

(define (questions-at-exit)
  (set! asked '())
  (commands:run files:save-buffers-kill-tuna)
  (reverse asked))

;; Each case refuses the last question, so Tuna stays for the next.
(options:set! files:confirm-exit? #t)

(define (ignore-output bytes end) (void))

(define sleeper (processes:start "sleep" '("600") ignore-output))

(test "C-x C-c asks before it ends a running process, as Emacs does, and then does not ask files:confirm-exit?'s question"
  (check-equal? #t (files:confirm-kill-processes?))
  (check-equal? #t (processes:query-on-exit? sleeper))
  (options:set! ask:yes-or-no-reader (answering #f))
  (check-equal? '("Active processes exist; kill them and exit anyway? ") (questions-at-exit)))

(test "with a modified file buffer too, it asks about the buffers first, then about the processes"
  (files-test:write-text! "~/kept.txt" "kept\n")
  (let ([kept (files:visit "~/kept.txt")])
    (buffers:replace! kept 1 1 "edited ")
    (options:set! ask:yes-or-no-reader (answering #t #f))
    (check-equal? '("Modified buffers exist; exit anyway? " "Active processes exist; kill them and exit anyway? ")
      (questions-at-exit))
    (files:not-modified kept)))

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

(test "with files:confirm-kill-processes? off it does not ask about processes"
  (options:set! files:confirm-kill-processes? #f)
  (options:set! ask:y-or-n-reader (answering #f))
  (check-equal? '("Really exit Tuna? ") (questions-at-exit))
  (options:unset! files:confirm-kill-processes?))


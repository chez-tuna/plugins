(import (tuna) (test) (test-runner) (hooks) (options) (ask) (commands) (keys) (tables) (ending))

;; Every reader refuses unless a test queues a yes, so no test ends this
;; Tuna; what a yes to every question does is in exiting.ss.
(define events '())

(define (note! event) (set! events (cons event events)))

(define (taken!) (let ([e (reverse events)]) (set! events '()) e))

(define answers '())

(define (answer! . given) (set! answers given))

(define (reader kind)
  (lambda (question)
    (note! (list kind question))
    (let ([a (if (null? answers) #f (car answers))])
      (unless (null? answers) (set! answers (cdr answers)))
      (if (eq? a 'quit) (raise (make-cancelled #f)) a))))

(options:set! ask:yes-or-no-reader (reader 'yes-or-no))
(options:set! ask:y-or-n-reader (reader 'y-or-n))

(define (asking name question)
  (lambda (verb)
    (note! (list name verb))
    question))

(test "C-x C-c runs ending:exit-tuna, and ending:restart-tuna has no key, as in Emacs"
  (check-equal? 'ending:exit-tuna (commands:command-name (tables:ref keys:global "C-x C-c")))
  (check-equal? #f (exists (lambda (binding) (eq? (cdr binding) ending:restart-tuna)) (keys:bindings keys:global))))

(test "with no entry to ask, ending:confirm-exit?, off by default, asks \"Really exit Tuna?\" with y or n, and a no keeps Tuna running"
  (check-equal? #f (ending:confirm-exit?))
  (options:set! ending:confirm-exit? #t)
  (commands:run ending:exit-tuna)
  (commands:run ending:restart-tuna)
  (check-equal? '((y-or-n "Really exit Tuna? ") (y-or-n "Really restart Tuna? ")) (taken!)))

(test "ending:confirm-exit? takes only a boolean"
  (check-equal? #t
    (guard (c [(assertion-violation? c) #t])
      (options:set! ending:confirm-exit? 'yes)
      #f)))

(test "C-u C-x C-c asks as C-x C-c does"
  (parameterize ([commands:prefix-argument '(4)])
    (commands:run ending:exit-tuna))
  (check-equal? '((y-or-n "Really exit Tuna? ")) (taken!)))

(define earlier (asking 'earlier "Earlier question? "))
(define silent (asking 'silent #f))
(define later (asking 'later "Later question? "))
(define last (asking 'last "Last question? "))

(test "entries are called with the verb in the hook's order, depth first, each after the answer to the one before, and each question is asked with yes or no; the first no stops the command, reporting nothing, and no \"Really\" question follows"
  (hooks:add! ending:questions later 10)
  (hooks:add! ending:questions last 20)
  (hooks:add! ending:questions earlier 0)
  (hooks:add! ending:questions silent 0)
  (answer! #t #f)
  (check-equal? '() (test-runner:reports-during (lambda () (commands:run ending:exit-tuna))))
  (check-equal? '((earlier exit) (yes-or-no "Earlier question? ") (silent exit) (later exit) (yes-or-no "Later question? "))
    (taken!))
  (answer! #f)
  (commands:run ending:restart-tuna)
  (check-equal? '((earlier restart) (yes-or-no "Earlier question? ")) (taken!)))

(test "a quit, C-g, in an answer ends the command unreported, and the later entries are not called"
  (answer! 'quit)
  (check-equal? '() (test-runner:reports-during (lambda () (commands:run ending:exit-tuna))))
  (check-equal? '((earlier exit) (yes-or-no "Earlier question? ")) (taken!)))

(define (refusing verb) (note! (list 'refusing verb)) (error 'unsent "a message is being sent"))

(test "an entry that raises makes the command raise, which is reported, and the later entries are not called"
  (hooks:add! ending:questions refusing 5)
  (answer! #t)
  (check-equal? '((unsent "a message is being sent"))
    (test-runner:shown-reports-during (lambda () (commands:run ending:exit-tuna))))
  (check-equal? '((earlier exit) (yes-or-no "Earlier question? ") (silent exit) (refusing exit)) (taken!))
  (hooks:remove! ending:questions refusing))

(test "with no reader for a question to ask, the command raises, and Tuna goes on"
  (options:unset! ask:yes-or-no-reader)
  (check-equal? '((ask:yes-or-no-reader "no reader is loaded"))
    (test-runner:shown-reports-during (lambda () (commands:run ending:exit-tuna))))
  (check-equal? '((earlier exit)) (taken!))
  (options:set! ask:yes-or-no-reader (reader 'yes-or-no)))

(for-each (lambda (entry) (hooks:remove! ending:questions entry)) (list earlier silent later last))

(define (clock-out verb)
  (note! (list 'clock-out verb))
  (ask:y-or-n? "Clock out before exiting? ")
  #f)

(test "an entry that offers something asks for itself and returns #f, and \"Really exit Tuna?\" still follows"
  (hooks:add! ending:questions clock-out)
  (answer! #t #f)
  (commands:run ending:exit-tuna)
  (check-equal? '((clock-out exit) (y-or-n "Clock out before exiting? ") (y-or-n "Really exit Tuna? ")) (taken!))
  (hooks:remove! ending:questions clock-out))

(define (on-thread thunk)
  (let ([result #f])
    (join-task
      (fork-task
        (lambda (restore)
          (set! result
            (guard (c [(and (who-condition? c) (message-condition? c)) (list (condition-who c) (condition-message c))])
              (thunk))))))
    result))

(test "the commands raise when not called on the main thread"
  (check-equal? '((ending:exit-tuna "not on the main thread") (ending:restart-tuna "not on the main thread"))
    (list (on-thread ending:exit-tuna) (on-thread ending:restart-tuna)))
  (check-equal? '() (taken!)))

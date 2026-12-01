(import (tuna) (test) (commands) (commands-test demo))

(define (ran) (getprop 'commands-test 'ran '()))

(test "the configuration defines a command under its id, and defining it again replaces it"
  (let ([notes (commands:command-named 'open-notes)])
    (check (commands:command? notes))
    (check-equal? 'open-notes (commands:command-name notes))
    (check-equal? 'other (commands:run notes))
    (check-equal? #f (commands:command? (getprop 'commands-test 'first-notes)))))

(test "the configuration's after-command entry sees each outermost run"
  (commands:run commands-test/demo:hello)
  (check-equal? '(commands-test/demo:hello open-notes) (ran)))


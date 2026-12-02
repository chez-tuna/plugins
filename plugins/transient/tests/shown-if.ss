(import (tuna) (test) (test-runner) (test-user) (views) (buffers) (layout) (tables) (commands) (keys) (transient) (transient-test))

(define log '())

(define shown? #t)

(commands:define-command (note [what 'none]) "Notes WHAT." (set! log (cons what log)))

(transient:define-menu m "A menu.")

(commands:define-command (show-m) "Shows m." (transient:show! m))

(keys:bind! keys:global "C-c t" show-m)

(define (report-messages thunk) (map condition-message (test-runner:reports-during thunk)))

(test-user:show! "|one\ntwo\n")

(transient:add! m "Arguments"
  (transient:shown-if (lambda () shown?) (transient:switch "- f" "Fast" "--fast"))
  (transient:switch "- v" "Verbose" "--verbose"))
(transient:add! m "Actions"
  (transient:shown-if (lambda () (not shown?)) (transient:command "a" "Apply" note 'apply)))

(test "an entry made with transient:shown-if is drawn while its predicate holds, as Transient's :if"
  (test-user:press! "C-c t")
  (check-equal? '(("Arguments" ("- f" "Fast" "--fast") ("- v" "Verbose" "--verbose"))) (transient-test:menu))
  (test-user:press! "- f")
  (check-equal? '(("Arguments" ("- f" "Fast" "*--fast") ("- v" "Verbose" "--verbose"))) (transient-test:menu))
  (test-user:press! "C-g"))

(test "while its predicate fails, it is not drawn and its key says it is not in the menu; a group of hidden entries only goes"
  (set! shown? #f)
  (test-user:press! "C-c t")
  (check-equal? '(("Arguments" ("- v" "Verbose" "--verbose")) ("Actions" ("a" "Apply"))) (transient-test:menu))
  (check-equal? '("- f is not in this menu") (report-messages (lambda () (test-user:press! "- f"))))
  (test-user:press! "a")
  (check-equal? '(apply) log)
  (set! shown? #t))

(test "transient:shown-if checks its arguments"
  (check-raises assertion-violation? (transient:shown-if #t (transient:switch "- f" "Fast" "--fast")))
  (check-raises assertion-violation? (transient:shown-if (lambda () #t) "- f")))

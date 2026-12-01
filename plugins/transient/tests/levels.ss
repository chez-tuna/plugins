(import (tuna) (test) (test-user) (test-runner) (options) (commands) (keys) (minibuffer) (completion) (transient) (transient-test) (minibuffer-test screen))

(define ran '())

(commands:define-command (note) "Notes that it ran." (set! ran (cons 'note ran)))

(transient:define-menu m "A menu with levels.")

(commands:define-command (show-m) "Shows m." (transient:show! m))

(keys:bind! keys:global "C-c l" show-m)

(transient:add! m "Limit"
  (transient:switch "- n" "Limit" "-n256")
  (transient:at-level 7 (transient:switch "= p" "First parent" "--first-parent"))
  (transient:at-level 5 (transient:command "x" "Rare" note)))

(transient:add-computed! m "Computed" (lambda () (list (transient:at-level 6 (transient:command "c" "Computed rare" note)))))

(test-user:show! "|one\n")

(define (keys-drawn) (map car (cdr (car (transient-test:menu)))))

(test "a menu shows the entries at or below its level, 4 by default; an entry added without a level is at 4"
  (test-user:press! "C-c l")
  (check-equal? '("Limit" ("- n" "Limit" "-n256")) (car (transient-test:menu)))
  (check-equal? 1 (length (transient-test:menu))))

(define (messages-during thunk) (map condition-message (test-runner:reports-during thunk)))

(test "the key of an entry above the menu's level runs nothing and says it is not in the menu"
  (check-equal? '("x is not in this menu") (messages-during (lambda () (test-user:press! "x"))))
  (check-equal? '() ran)
  (test-user:press! "C-g"))

(test "C-x l asks the level among 1 to 7, the menu's own first, and the menu shows the entries up to it; digits go to the question, not the menu"
  (test-user:press! "C-c l C-x l")
  (check-equal? '("Show entries up to level (default 4): ") (minibuffer-test/screen:questions))
  (test-user:type! "6")
  (test-user:press! "RET")
  (check-equal? '(("Limit" ("- n" "Limit" "-n256") ("x" "Rare")) ("Computed" ("c" "Computed rare"))) (transient-test:menu))
  (test-user:press! "x")
  (check-equal? '(note) ran)
  (test-user:press! "C-c l C-x l")
  (check-equal? '("Show entries up to level (default 6): ") (minibuffer-test/screen:questions))
  (test-user:type! "7")
  (test-user:press! "RET")
  (check-equal? '("Limit" ("- n" "Limit" "-n256") ("= p" "First parent" "--first-parent") ("x" "Rare")) (car (transient-test:menu)))
  (test-user:press! "C-g"))

(test "C-g at the question leaves the level as it was and the menu open"
  (test-user:press! "C-c l C-x l")
  (check (cancelled? (car (test-runner:reports-during (lambda () (test-user:press! "C-g"))))))
  (check-equal? '("Limit" ("- n" "Limit" "-n256") ("= p" "First parent" "--first-parent") ("x" "Rare")) (car (transient-test:menu)))
  (test-user:press! "C-g"))

(test "transient:default-level is the level of a menu that has none of its own"
  (transient:define-menu other "Another menu.")
  (transient:add! other #f (transient:switch "a" "All" "--all") (transient:at-level 5 (transient:switch "b" "Both" "--both")))
  (options:set! transient:default-level 5)
  (transient:show! other)
  (test-user:settle)
  (check-equal? '(("a" "All" "--all") ("b" "Both" "--both")) (car (transient-test:menu)))
  (test-user:press! "C-g")
  (options:unset! transient:default-level))

(test "transient:at-level refuses a level outside 1 to 7"
  (check-raises assertion-violation? (transient:at-level 8 (transient:switch "a" "All" "--all")))
  (check-raises assertion-violation? (transient:at-level 0 (transient:switch "a" "All" "--all"))))

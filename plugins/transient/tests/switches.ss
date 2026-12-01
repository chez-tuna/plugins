(import (tuna) (test) (test-user) (commands) (keys) (transient) (transient-test))

(define ran '())

(commands:define-command (log-it [arguments (transient:arguments m)])
  "Notes the menu's arguments."
  (set! ran (cons arguments ran)))

(transient:define-menu m "A log menu." (incompatible ("--topo-order" "--reverse")))

(commands:define-command (show-m) "Shows m." (transient:show! m))

(keys:bind! keys:global "C-c l" show-m)

(transient:add! m "Commit ordering"
  (transient:switches "- o" "Order commits by" "--~a-order" '("topo" "author-date" "date"))
  (transient:switch "- r" "Reverse order" "--reverse"))

(transient:add! m "Log" (transient:command "l" "current" log-it))

(test-user:show! "|one\n")

;; Each choice of the entry as drawn: its text and whether it is the one in.
(define (choices)
  (map (lambda (part) (list (test-user:element-text part) (equal? "transient-value" (test-user:element-attribute part "class"))))
       (filter (lambda (child)
                 (and (pair? child) (symbol? (car child)) (not (eq? (car child) '\x40;))
                      (member (test-user:element-attribute child "class") '("transient-value" "transient-inactive"))))
               (cdr (car (test-user:elements (test-user:screen) "transient-choices"))))))

(test "a switches entry draws its description, then its format with the choices in brackets, none in at first"
  (test-user:press! "C-c l")
  (check-equal? '("Commit ordering" ("- o" "Order commits by" "--[topo|author-date|date]-order") ("- r" "Reverse order" "--reverse"))
                (car (transient-test:menu)))
  (check-equal? '(("topo" #f) ("author-date" #f) ("date" #f)) (choices)))

(test "its key puts in each choice's argument in turn, taking the other out, and after the last none"
  (test-user:press! "- o")
  (check-equal? '(("topo" #t) ("author-date" #f) ("date" #f)) (choices))
  (test-user:press! "- o")
  (check-equal? '(("topo" #f) ("author-date" #t) ("date" #f)) (choices))
  (test-user:press! "- o - o")
  (check-equal? '(("topo" #f) ("author-date" #f) ("date" #f)) (choices))
  (test-user:press! "- o l")
  (check-equal? '("--topo-order") (car ran)))

(test "a choice's argument follows the menu's incompatible sets, as any argument put in"
  (test-user:press! "C-c l - o - r")
  (check-equal? '(("topo" #f) ("author-date" #f) ("date" #f)) (choices))
  (test-user:press! "- o l")
  (check-equal? '("--topo-order") (car ran)))

(test "transient:switches refuses a format without ~a and an empty list of choices"
  (check-raises assertion-violation? (transient:switches "o" "Order" "--order" '("topo")))
  (check-raises assertion-violation? (transient:switches "o" "Order" "--~a-order" '())))

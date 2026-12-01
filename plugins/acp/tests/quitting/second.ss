(import (test) (test-runner) (acp) (acp-test) (acp-test fake))

;; acp starts the sessions it saved in a task, which runs after this form.
(acp-test:use-fake!)

(test "the session open at quit opens again on its session, by a new agent that loads it with the configuration options set in it"
  (test-runner:wait-until (lambda () (pair? (acp:sessions))))
  (let ([s (car (acp:sessions))])
    (acp-test:idle s)
    (check-equal? 1 (length (acp:sessions)))
    (check-equal? '((user "(say \"m1\" \"Kept\")") (reply "Kept") (user "(gate \"never\")")) (acp-test:transcript s))
    (check-equal? 2 (length (acp-test/fake:started)))
    (check-equal? "haiku" (acp:config-option-value (acp:session-model s)))
    (let ([load (find (lambda (m) (equal? (cdr (assoc "method" m)) "session/load"))
                      (filter (lambda (m) (assoc "method" m)) (acp-test/fake:received (acp-test:agent-pid s))))])
      (check-equal? '#((("configId" . "model") ("value" . "haiku")))
        (cdr (assoc "configOptions" (cdr (assoc "params" load))))))))

(import (tuna) (test) (test-runner) (tables) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(test "unloading acp stops each agent's program with its process group, and loading it opens the sessions again on a new program, each with its conversation and the options set in it"
  (let* ([s (acp-test:started (getenv "HOME"))] [pid (acp-test:agent-pid s)] [children (acp-test:child-pids s)])
    (acp-test:turn! s "(say \"m1\" \"Kept\")")
    (acp:set-config-option! s (acp:session-model s) "haiku")
    (unload-owner! (module-owner '(acp)))
    (check (acp-test/fake:ended-within? (cons pid children) 2))
    (load-module! '(acp))
    (load-module! '(acp-test))
    (test-runner:wait-until (lambda () (pair? (acp:sessions))))
    (let ([s (car (acp:sessions))])
      (acp-test:idle s)
      (check (not (= pid (acp-test:agent-pid s))))
      (check-equal? '((user "(say \"m1\" \"Kept\")") (reply "Kept")) (acp-test:transcript s))
      (check-equal? "haiku" (acp:config-option-value (acp:session-model s)))
      (check-equal? 1 (length (acp-test:child-pids s))))))

(test "a listing still waiting when acp unloads raises acp:&refused"
  (tables:set! acp:agents 'listed (acp:agent "Listed" (acp-test/fake:command)))
  (let ([t (spawn-task
             (lambda (restore)
               (guard (c [(acp:refused? c) (list 'refused (condition-message c))])
                 (acp:saved-sessions 'listed (getenv "HOME")))))])
    (test-runner:wait-until (lambda () (eq? (task-state t) 'paused)))
    (unload-owner! (module-owner '(acp)))
    (test-runner:wait-until (lambda () (eq? (task-state t) 'done)))
    (check-equal? '(refused "acp was unloaded") (test-runner:join t)))
  (load-module! '(acp))
  (load-module! '(acp-test)))

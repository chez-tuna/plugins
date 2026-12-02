(import (tuna) (test) (test-runner) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define home (getenv "HOME"))

(define (aged! id when)
  (system (string-append "touch -d '" when "' " (acp-test/fake:folder) "/sessions/" id ".meta")))

(define (closed! when)
  (let ([s (acp-test:started home)])
    (acp:close! s)
    (aged! (acp:session-id s) when)
    (acp:session-id s)))

(define (loaded-options s)
  (let ([load (find (lambda (m) (equal? (cdr (assoc "method" m)) "session/load"))
                    (filter (lambda (m) (assoc "method" m)) (acp-test/fake:received (acp-test:agent-pid s))))])
    (let ([options (assoc "configOptions" (cdr (assoc "params" load)))])
      (and options (cdr options)))))

(test "acp:saved-sessions lists the folder's sessions newest first, whatever order the agent gives"
  (let* ([middle (closed! "3 hours ago")] [oldest (closed! "2 days ago")] [newest (closed! "1 minute ago")])
    (check-equal? (list newest middle oldest) (map acp:saved-session-id (acp:saved-sessions 'fake home)))))

(test "a session loaded again after it closed is loaded with the configuration options set in it"
  (let ([s (acp-test:started home)])
    (acp:set-config-option! s (acp:session-model s) "haiku")
    (acp:close! s)
    (let ([again (acp:start 'fake home (acp:session-id s))])
      (acp-test:idle again)
      (check-equal? '#((("configId" . "model") ("value" . "haiku"))) (loaded-options again))
      (check-equal? "haiku" (acp:config-option-value (acp:session-model again)))
      (acp:close! again))))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "the options set in a closed session outlive a restart"
  (let ([restarted (string-append home "/restarted")])
    (passes "saved/first.ss" restarted)
    (passes "saved/second.ss" restarted)))

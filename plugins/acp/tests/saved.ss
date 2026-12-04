(import (tuna) (test) (test-runner) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define home (getenv "HOME"))

(define (touch-stamp seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~4,'0d~2,'0d~2,'0d~2,'0d~2,'0d.~2,'0d" (date-year d) (date-month d) (date-day d) (date-hour d)
      (date-minute d) (date-second d))))

(define (aged! id seconds-ago)
  (system (format "touch -t ~a ~a/sessions/~a.meta" (touch-stamp (- (time-second (current-time)) seconds-ago))
            (acp-test/fake:folder) id)))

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
  (let* ([middle (closed! (* 3 60 60))] [oldest (closed! (* 2 24 60 60))] [newest (closed! 60)])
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

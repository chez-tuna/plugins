(import (tuna) (test) (test-runner) (hooks) (tables) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define (last-item s) (car (reverse (acp-test:transcript s))))

(define refused '())

(hooks:add! acp:prompt-refused (lambda (s text) (set! refused (cons text refused))))

(test "an agent killed while its sessions run has what is left of its process group stopped: within 2 s none of its children runs; then each session is exited, with a notice, and its permissions go"
  (let* ([s1 (acp-test:started (getenv "HOME"))] [s2 (acp-test:started (getenv "HOME"))]
         [pid (acp-test:agent-pid s1)] [children (append (acp-test:child-pids s1) (acp-test:child-pids s2))])
    (check-equal? 2 (length children))
    (check (for-all acp-test/fake:running? children))
    (acp:send! s1 "(tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\")")
    (acp-test:permission s1 "t1")
    (acp:send! s2 "(say \"m1\" \"Working\") (gate \"never\")")
    (test-runner:wait-until (lambda () (member '(reply "Working") (acp-test:transcript s2))))
    (acp-test/fake:kill! pid)
    (check (acp-test/fake:ended-within? children 2))
    (test-runner:wait-until (lambda () (and (eq? (acp:session-activity s1) 'exited) (eq? (acp:session-activity s2) 'exited))))
    (check-equal? '() (acp:session-permissions s1))
    (check-equal? '((user "(tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\")") (tool "t1" pending)
                    (notice error "Fake was ended by signal 9."))
      (acp-test:transcript s1))
    (check-equal? '((user "(say \"m1\" \"Working\") (gate \"never\")") (reply "Working") (notice error "Fake was ended by signal 9."))
      (acp-test:transcript s2))
    (check-equal? '() refused)
    (check-equal? #f (acp:session-last-stop s2))
    (check-equal? #f (acp:session-connection s1))
    (check-equal? '(refused "Fake has exited") (acp-test:outcome (acp-test:in-task (lambda () (acp:send! s1 "hello")))))))

(test "an agent that exits gives its status and the end of its error output; acp:restart! starts it again and loads the session, with one child for it and none left of the old agent"
  (let* ([s (acp-test:started (getenv "HOME"))] [old-children (acp-test:child-pids s)])
    (acp-test:turn! s "(say \"m1\" \"Before\")")
    (acp:send! s "(exit 1 \"first line\\nlast line\\n\")")
    (test-runner:wait-until (lambda () (eq? (acp:session-activity s) 'exited)))
    (check (acp-test/fake:ended-within? old-children 2))
    (check-equal? '(notice error "Fake exited with status 1.\nfirst line\nlast line") (last-item s))
    (acp:restart! s)
    (acp-test:idle s)
    (check-equal? '((user "(say \"m1\" \"Before\")") (reply "Before") (user "(exit 1 \"first line\\nlast line\\n\")"))
      (acp-test:transcript s))
    (let ([children (acp-test:child-pids s)])
      (check-equal? 1 (length children))
      (check (acp-test/fake:running? (car children))))
    (check-equal? '(refused "Fake is running") (acp-test:outcome (acp-test:in-task (lambda () (acp:restart! s)))))))

(define (prefix? p text) (and (>= (string-length text) (string-length p)) (string=? p (substring text 0 (string-length p)))))

(test "an agent whose program is not found gives each session a notice naming the command, processes reports it, and acp:saved-sessions refuses at once"
  (tables:set! acp:agents 'missing (acp:agent "Missing" '("/nonexistent/acp-agent")))
  (let* ([outcome #f]
         [reports
          (test-runner:reports-during
            (lambda ()
              (let ([s (acp:start 'missing (getenv "HOME"))])
                (test-runner:wait-until (lambda () (eq? (acp:session-activity s) 'exited)))
                (let ([notices (filter (lambda (d) (eq? (car d) 'notice)) (acp-test:transcript s))])
                  (check-equal? 1 (length notices))
                  (let ([text (caddr (car notices))] [tail " Its command is (\"/nonexistent/acp-agent\"), in acp:agents."])
                    (check (prefix? "Missing could not start: " text))
                    (check (string=? tail (substring text (- (string-length text) (string-length tail)) (string-length text)))))))
              (let ([t (acp-test:in-task (lambda () (acp:saved-sessions 'missing (getenv "HOME"))))])
                (test-runner:wait-until (lambda () (eq? (task-state t) 'done)))
                (set! outcome (acp-test:outcome t)))))])
    (check-equal? 'refused (car outcome))
    (check (pair? reports))
    (check (for-all (lambda (c) (prefix? "cannot run /nonexistent/acp-agent" (condition-message c))) reports))
    (check-equal? '() refused)))

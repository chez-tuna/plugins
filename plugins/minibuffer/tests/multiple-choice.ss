(import (tuna) (test) (test-user) (test-runner) (echo-area) (ask) (minibuffer) (minibuffer-test reading) (minibuffer-test screen))

(define options
  (list (ask:option "d" "detach HEAD & delete" "--detach")
        (ask:option "c" "checkout main & delete" "main")
        (ask:option "a" "abort" #f)))

(define (asking) (minibuffer-test/reading:start! (lambda () (ask:multiple-choice "Branch feature is checked out.  " options))))

(test "a one-key choice shows the question and each option's label with its key marked; one key returns its option's value, and the echo area shows the question and the key"
  (let ([r (asking)])
    (check-equal? '("Branch feature is checked out.  [d]etach HEAD & delete, [c]heckout main & delete, or [a]bort ")
                  (minibuffer-test/screen:questions))
    (test-user:press! "c")
    (check-equal? "main" (minibuffer-test/reading:result r))
    (check-equal? "Branch feature is checked out.  [d]etach HEAD & delete, [c]heckout main & delete, or [a]bort c"
                  (echo-area:current-message)))
  (let ([r (asking)])
    (test-user:press! "a")
    (check-equal? #f (minibuffer-test/reading:result r))))

(test "another key says which keys answer and waits, RET answers nothing, and C-g quits"
  (let ([r (asking)])
    (test-user:press! "x")
    (check-equal? '(waiting " [Please answer d, c or a]") (list (minibuffer-test/reading:result r) (minibuffer-test/screen:bracket)))
    (test-user:press! "RET")
    (check-equal? 'waiting (minibuffer-test/reading:result r))
    (test-user:press! "d")
    (check-equal? "--detach" (minibuffer-test/reading:result r)))
  (check-equal? 'cancelled (minibuffer-test/reading:quit! (asking))))

(test "a label without its key gets the key before it"
  (let ([r (minibuffer-test/reading:start!
             (lambda () (ask:multiple-choice "Go? " (list (ask:option "y" "go on" #t) (ask:option "n" "stop" #f)))))])
    (check-equal? '("Go? [y] go on, or [n] stop ") (minibuffer-test/screen:questions))
    (test-user:press! "y")
    (check-equal? #t (minibuffer-test/reading:result r))))

(test "minibuffer:read-multiple-choice checks its arguments"
  (check-raises (test-runner:raised-with 'minibuffer:read-multiple-choice "not a string") (minibuffer:read-multiple-choice 'q options))
  (check-raises (test-runner:raised-with 'minibuffer:read-multiple-choice "not a non-empty list of ask:option values")
    (minibuffer:read-multiple-choice "Q? " '())))

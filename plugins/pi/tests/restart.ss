(import (tuna) (test) (test-runner) (processes) (processes-test holding))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (made-home name)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home "restart/init.ss")
    home))

(test "a held Pi outlives a quit, and the next start takes it back mid-reply"
  (let ([home (made-home "restarted")])
    (passes "restart/first.ss" home)
    (passes "restart/second.ss" home)))

(test "a chat whose Pi's holder is gone starts Pi again on its session, with pi:command as the configuration sets it"
  (let ([home (made-home "relaunched")])
    (passes "restart/first.ss" home)
    (let* ([pi (call-with-input-file (string-append home "/pi-pid") read)]
           [holder (processes-test/holding:parent pi)])
      (processes-test/holding:kill! holder 9)
      (check (processes-test/holding:ended-within? (list pi holder) 3)))
    ;; The configuration sets pi:command, as it runs before pi starts the
    ;; chats it saved; a test file's form could run after.
    (test-runner:make-home! home "restart/relaunched-init.ss")
    (passes "restart/relaunched.ss" home)))

(test "a second Tuna of the data folder says the first has the chat's Pi, and starts no second Pi"
  (let* ([home (made-home "elsewhere")] [tuna (car (command-line))] [ended #f])
    (passes "restart/first.ss" home)
    (let ([first (processes:start tuna (list (string-append "--test-file=" (test-runner:plugins-folder) "/pi/tests/restart/holding.ss"))
                   (lambda (bytes end) (void)) (lambda (status) (set! ended #t))
                   (processes:options [directory home] [environment (test-runner:home-environment home)]))])
      (test-runner:wait-until (lambda () (file-exists? (string-append home "/attached"))))
      (passes "restart/elsewhere.ss" home)
      (processes:signal! first (processes:signal term))
      (test-runner:wait-until (lambda () ended)))))

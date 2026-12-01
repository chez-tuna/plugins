(import (tuna) (test) (test-runner) (timers) (processes) (processes-test recorder) (processes-test setting))

(define (violation thunk)
  (guard (c [(assertion-violation? c) (list (condition-who c) (condition-message c))])
    (thunk)
    'no-violation))

(define (ignore-output bytes end) (void))

(define (split-on-dash s)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) #\-) (loop (+ i 1) (+ i 1) (cons (substring s start i) parts))]
      [else (loop (+ i 1) start parts)])))

(test "a user process belongs to no module, and its id holds three numbers, so an id kept in saved data never names another process"
  (let ([shell (processes:start-for-user "sleep" '("5"))])
    (check-equal? #f (processes:owner shell))
    (let ([parts (split-on-dash (processes:id shell))])
      (check-equal? 3 (length parts))
      (check (for-all string->number parts)))
    (processes:stop! shell)))

(test "a module follows a user process: the output still in the log, then new output, the end and the exit status"
  (let* ([r (processes-test/recorder:make)]
         [shell (processes:start-for-user "sh" '("-c" "printf 'a\\nb\\n'; read line; printf 'c\\n'"))])
    (test-runner:wait-until (lambda () (= (processes:output-end shell) 4)))
    (processes:attach! shell (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r))
    (processes:send! shell "\n")
    (let ([events (processes-test/recorder:wait-for-exit r)])
      (check-equal? "a\nb\nc\n" (apply string-append (map cadr (filter (lambda (e) (eq? (car e) 'output)) events))))
      (check-equal? '((eof 6) (exit 0)) (list-tail events (- (length events) 2))))
    (check (not (memq shell (processes:all))))))

(test "an ended user process stays in processes:all until an attachment's on-exit has run"
  (let ([r (processes-test/recorder:make)] [later (processes:start-for-user "printf" '("done\n"))])
    (test-runner:wait-until (lambda () (and (processes:status later) (= (processes:output-end later) 5))))
    (check-equal? 0 (processes:status later))
    (check (memq later (processes:all)))
    (processes:attach! later (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r))
    (check-equal? '((output "done\n" 5) (eof 5) (exit 0)) (processes-test/recorder:wait-for-exit r))
    (check (not (memq later (processes:all))))))

(test "attaching again from the same module replaces its attachment"
  (let* ([first-calls '()] [r (processes-test/recorder:make)]
         [talker (processes:start-for-user "sh" '("-c" "read line; echo \"$line\""))])
    (processes:attach! talker
      (lambda (bytes end) (set! first-calls (cons 'output first-calls)))
      (lambda (status) (set! first-calls (cons 'exit first-calls))))
    (processes:attach! talker (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r))
    (processes:send! talker "hello\n")
    (check-equal? '((output "hello\n" 6) (eof 6) (exit 0)) (processes-test/recorder:wait-for-exit r))
    (check-equal? '() first-calls)))

(test "stopping a user process that has ended and that nobody follows removes it from processes:all"
  (let ([unfollowed (processes:start-for-user "true" '())])
    (test-runner:wait-until (lambda () (processes:status unfollowed)))
    (check (memq unfollowed (processes:all)))
    (processes:stop! unfollowed)
    (check (not (memq unfollowed (processes:all))))))

(define (counting)
  (let ([taken 0] [ended #f] [status #f])
    (values
      (lambda (bytes end) (if (eof-object? bytes) (set! ended end) (set! taken (+ taken (bytevector-length bytes)))))
      (lambda (s) (set! status s))
      (lambda ()
        (test-runner:wait-until (lambda () status))
        (list taken ended status)))))

(test "a user process nobody follows drops its oldest output by default, and attaching starts at the oldest kept"
  (processes-test/setting:with processes:log-size 1000
    (lambda ()
      (let ([flood (processes:start-for-user "head" '("-c" "200000" "/dev/zero"))])
        (test-runner:wait-until (lambda () (= (processes:output-end flood) 200000)))
        (let-values ([(on-output on-exit result) (counting)])
          (processes:attach! flood on-output on-exit)
          (check-equal? '(1000 200000 0) (result)))))))

(test "with full-log pause a user process stops reading once its log is full, so it waits and nothing it writes is lost"
  (processes-test/setting:with processes:log-size 1000
    (lambda ()
      (let ([held (processes:start-for-user "head" '("-c" "200000" "/dev/zero")
                    (processes:options [full-log (processes:full-log pause)]))])
        (test-runner:wait-until (lambda () (= (processes:output-end held) 1000)))
        (timers:sleep 0.2)
        (check-equal? 1000 (processes:output-end held))
        (check-equal? #f (processes:status held))
        (let-values ([(on-output on-exit result) (counting)])
          (processes:attach! held on-output on-exit)
          (check-equal? '(200000 200000 0) (result)))))))

(test "processes:attach! checks its arguments"
  (let ([held (processes:start-for-user "sleep" '("5"))])
    (test-runner:wait-until (lambda () (processes:pid held)))
    (check-equal? '(processes:attach! "not a user process")
      (violation (lambda () (processes:attach! (processes:start "true" '() ignore-output) ignore-output))))
    (check-equal? '(processes:attach! "not a process") (violation (lambda () (processes:attach! 'held ignore-output))))
    (check-equal? '(processes:attach! "not a procedure") (violation (lambda () (processes:attach! held 'output))))
    (processes:stop! held)))

(test "a user process asks before a quit ends it unless told not to, as Emacs's process-query-on-exit-flag; an own process does not"
  (let ([user (processes:start-for-user "sleep" '("600"))]
        [own (processes:start "sleep" '("600") ignore-output)])
    (check-equal? '(#t #f) (map processes:query-on-exit? (list user own)))
    (processes:set-query-on-exit! user #f)
    (processes:set-query-on-exit! own #t)
    (check-equal? '(#f #t) (map processes:query-on-exit? (list user own)))
    (check-equal? '(processes:set-query-on-exit! "not a boolean")
      (violation (lambda () (processes:set-query-on-exit! user 'yes))))
    (check-equal? '(processes:query-on-exit? "not a process") (violation (lambda () (processes:query-on-exit? 'user))))
    (processes:stop! user)
    (processes:stop! own)))

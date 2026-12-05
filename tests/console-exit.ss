(import (tuna) (test) (test-runner) (start-test))

(define (home name)
  (let ([folder (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! folder)
    folder))

;; A home's configuration keeps the test run's sources, after the text,
;; so the plugins it imports are found.
(define (write-file! path text)
  (let ([sources (if (file-exists? path)
                     (filter (lambda (form) (and (pair? form) (eq? (car form) 'source)))
                             (call-with-input-file path (lambda (p) (let loop () (let ([x (read p)]) (if (eof-object? x) '() (cons x (loop))))))))
                     '())])
    (call-with-output-file path
      (lambda (p) (put-string p text) (for-each (lambda (form) (newline p) (write form p)) sources))
      'replace)))

(define (read-datum path) (and (file-exists? path) (call-with-input-file path read)))

(define (seconds-now)
  (let ([t (current-time 'time-monotonic)]) (+ (time-second t) (/ (time-nanosecond t) 1e9))))

(test "exit's status is the process's, whichever thread calls it, even when input ends while exit actions run"
  (let ([folder (home "slow")])
    (write-file! (string-append folder "/.config/tuna/init.ss")
      (string-append
        "(import (tuna))\n(import (rename (only (chezscheme) sleep) (sleep chez:sleep)))\n"
        "(on-exit (lambda () (chez:sleep (make-time 'time-duration 100000000 0))))\n(import (console))\n"))
    (for-each
      (lambda (form)
        (let ([r (start-test:start (start-test:tuna) folder '() '())])
          (start-test:send! r form)
          (start-test:close-input! r)
          (let-values ([(status output errors) (start-test:wait r)])
            (check-equal? 4 status))))
      '("(exit 4)\n" "(join-task (fork-task (lambda (restore) (exit 4))))\n"))))

(test "the main thread writes and exits while the console waits for input"
  (let ([folder (home "waiting")])
    (write-file! (string-append folder "/.config/tuna/init.ss")
      (string-append
        "(import (tuna))\n(import (rename (only (chezscheme) sleep) (sleep chez:sleep)))\n"
        "(fork-task (lambda (restore) (chez:sleep (make-time 'time-duration 200000000 0))\n"
        "  (spawn-task (lambda (restore) (call-with-output-file (string-append (getenv \"HOME\") \"/posted\") (lambda (p) (write 'posted p)))))\n"
        "  (chez:sleep (make-time 'time-duration 300000000 0))\n  (exit 5)))\n(import (console))\n"))
    (let* ([started (seconds-now)] [r (start-test:start (start-test:tuna) folder '() '())])
      (let-values ([(status output errors) (start-test:wait r)])
        (check-equal? 5 status)
        (check-equal? 'posted (read-datum (string-append folder "/posted")))
        (check (< (- (seconds-now) started) 3))))))

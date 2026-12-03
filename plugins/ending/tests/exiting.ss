(import (tuna) (test) (test-runner) (processes))

(define (read-lines file)
  (if (file-exists? file)
      (call-with-input-file file
        (lambda (p) (let loop () (let ([line (get-line p)]) (if (eof-object? line) '() (cons line (loop)))))))
      '()))

(define (events-of name arguments)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home (string-append "exiting/" name ".ss"))
    (let-values ([(status output errors)
                  (processes:run (car (command-line)) arguments ""
                    (processes:options [directory home] [environment (test-runner:home-environment home)] [separate-stderr #t]))])
      (check-equal? 0 status)
      (check-equal? "" (utf8->string errors))
      (read-lines (string-append home "/events")))))

(test "with no entry to ask and ending:confirm-exit? off, C-x C-c exits at once, needing no reader"
  (check-equal? '() (events-of "unasked" '())))

(test "with ending:confirm-exit? on, a yes to \"Really exit Tuna?\" exits"
  (check-equal? '("asked: Really exit Tuna? ") (events-of "confirmed" '())))

(test "once an entry's question has been answered yes, nothing more is asked, though ending:confirm-exit?, set in init.ss's use-plugin, is on"
  (check-equal? '("called with exit" "asked: A message is unsent; exit anyway? ") (events-of "asked" '())))

(test "ending:restart-tuna asks with restart for the verb, then ends Tuna and starts it again with the same arguments, where the kernel's exit asks nothing"
  (check-equal? '("called with restart" "asked: Something is unsaved; restart anyway? " "started again with (\"e.txt\")")
    (events-of "restarting" '("e.txt"))))

(test "the kernel's exit and restart call no entry"
  (check-equal? '() (events-of "kernel-exit" '()))
  (check-equal? '("started again") (events-of "kernel-restart" '())))

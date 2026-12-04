(import (tuna) (test) (test-runner) (timers) (processes) (processes-test recorder) (processes-test family)
        (processes-test quitting))

(define (pids-of home kind) (processes-test/family:pids (string-append home "/" kind)))

(define (start-tuna name configuration kinds)
  (let ([home (string-append (getenv "HOME") "/" name)] [r (processes-test/recorder:make)])
    (test-runner:make-home! home configuration)
    (let ([tuna (processes:start (car (command-line)) '()
                  (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r)
                  (processes:options [directory home] [environment (test-runner:home-environment home)]))])
      (test-runner:wait-until (lambda () (for-all (lambda (kind) (pids-of home kind)) kinds)))
      (values tuna r home))))

(define (ended-within-two-seconds? pids)
  (let ([from (real-time)])
    (test-runner:wait-until (lambda () (not (exists processes-test/family:running? pids))))
    (<= (- (real-time) from) 2000)))

(define (ended-kinds home kinds)
  (ended-within-two-seconds? (apply append (map (lambda (kind) (pids-of home kind)) kinds))))

(define (left-group-runs-on home)
  (let ([pids (pids-of home "left-group")])
    (check (not (processes-test/family:running? (car pids))))
    (check (processes-test/family:running? (cadr pids)))
    (processes:run "kill" (list (number->string (cadr pids))))))

(test "at exit, programs on pipes end within 2 s with their groups: one whose group ignores SIGHUP by SIGKILL a second later, a child whose leader has ended; a terminal's session is hung up; a child that left its group runs on"
  (let-values ([(tuna r home) (start-tuna "exiting" "quitting/exiting.ss" processes-test/quitting:kinds)])
    (processes-test/recorder:wait-for-exit r)
    (check (ended-kinds home '("staying" "leaving" "ignoring" "terminal")))
    (left-group-runs-on home)))

;; SIGUSR1 is 10 on Linux, 30 on macOS.
(define usr1-number
  (let-values ([(status output errors) (processes:run "perl" '("-MPOSIX" "-e" "print SIGUSR1"))])
    (string->number (utf8->string output))))

(test "at SIGUSR1, which no plugin handles, programs on pipes end within 2 s with their groups"
  (let-values ([(tuna r home) (start-tuna "terminated" "quitting/staying.ss" processes-test/quitting:kinds)])
    (processes:signal! tuna (processes:signal usr1))
    (check-equal? (list 'exit (- usr1-number)) (car (reverse (processes-test/recorder:wait-for-exit r))))
    (check (ended-kinds home '("staying" "leaving" "ignoring" "terminal")))
    (left-group-runs-on home)))

(test "at SIGKILL, programs on pipes end within 2 s with their groups"
  (let-values ([(tuna r home) (start-tuna "killed" "quitting/staying.ss" processes-test/quitting:kinds)])
    (processes:signal! tuna (processes:signal kill))
    (check-equal? '(exit -9) (car (reverse (processes-test/recorder:wait-for-exit r))))
    (check (ended-kinds home '("staying" "leaving" "ignoring" "terminal")))
    (left-group-runs-on home)))

(test "at exit, programs whose start is still under way, stopped or not, end with Tuna"
  (let ([home (string-append (getenv "HOME") "/starting")] [r (processes-test/recorder:make)])
    (test-runner:make-home! home "quitting/starting.ss")
    (processes:start (car (command-line)) '() (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r)
      (processes:options [directory home] [environment (test-runner:home-environment home)]))
    (processes-test/recorder:wait-for-exit r)
    (timers:sleep 0.5)
    (let ([written (filter values
                     (map (lambda (name) (pids-of home name))
                          (apply append (map (lambda (i) (list (format "running-~a" i) (format "stopped-~a" i))) (iota 8)))))])
      (check (pair? written))
      (check (ended-within-two-seconds? (apply append written))))))

(test "at exit, a start under way for more than a second is not waited for, and processes warns that its program may outlive Tuna"
  (let ([home (string-append (getenv "HOME") "/slow-start")])
    (test-runner:make-home! home "quitting/slow-start.ss")
    (let-values ([(status output errors)
                  (processes:run (car (command-line)) '() ""
                    (processes:options [directory home] [separate-stderr #t]
                      [environment (test-runner:home-environment home)]))])
      (check-equal? 0 status)
      (check-equal? "! (processes) processes: a program still starting may outlive Tuna\n" (utf8->string errors)))))

(test "a watcher that has died is replaced at the next start, and the new one holds every group, so they end at SIGKILL"
  (let-values ([(tuna r home) (start-tuna "replaced" "quitting/replacing.ss" '("before" "after"))])
    (processes:signal! tuna (processes:signal kill))
    (check-equal? '(exit -9) (car (reverse (processes-test/recorder:wait-for-exit r))))
    (check (ended-kinds home '("before" "after")))))

;; Tuna finds its plugins' libraries with git, which it runs through env;
;; the PATH holds those and no sh.
(define (path-without-sh folder)
  (for-each
    (lambda (program)
      (processes:run "ln" (list "-s" (processes:program-path program) (string-append folder "/" program))))
    '("git" "env"))
  folder)

(test "when sh cannot start the watcher, processes warns and programs still start"
  (let ([home (string-append (getenv "HOME") "/no-shell")])
    (test-runner:make-home! home "quitting/no-shell.ss")
    (let-values ([(status output errors)
                  (processes:run (car (command-line)) '() ""
                    (processes:options [directory home] [separate-stderr #t]
                      [environment (cons (cons "PATH" (path-without-sh (string-append home "/tmp")))
                                         (test-runner:home-environment home))]))])
      (check-equal? 0 status)
      (check-equal? "! (processes) processes: cannot start the watcher; programs on pipes outlive Tuna\n" (utf8->string errors))
      (check-equal? 0 (call-with-input-file (string-append home "/status") read)))))

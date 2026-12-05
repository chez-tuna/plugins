(import (tuna) (test) (test-runner) (processes) (processes-test recorder) (processes-test family)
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

;; The watcher hangs each group up and sends SIGKILL a second later; a
;; group that ignores the hang-up shows both, in that order.
(define (ended pids)
  (test-runner:wait-until (lambda () (not (exists processes-test/family:running? pids)))
    (lambda () (filter processes-test/family:running? pids))))

(define (ended-kinds home kinds)
  (ended (apply append (map (lambda (kind) (pids-of home kind)) kinds)))
  (when (member "ignoring" kinds)
    (check-equal? '(hup) (processes-test/family:signals (string-append home "/ignoring")))))

(define (left-group-runs-on home)
  (let ([pids (pids-of home "left-group")])
    (check (not (processes-test/family:running? (car pids))))
    (check (processes-test/family:running? (cadr pids)))
    (processes:run "kill" (list (number->string (cadr pids))))))

(test "at exit, programs on pipes end with their groups: one whose group ignores SIGHUP by a SIGKILL after the hang-up, a child whose leader has ended; a terminal's session is hung up; a child that left its group runs on"
  (let-values ([(tuna r home) (start-tuna "exiting" "quitting/exiting.ss" processes-test/quitting:kinds)])
    (processes-test/recorder:wait-for-exit r)
    (ended-kinds home '("staying" "leaving" "ignoring" "terminal"))
    (left-group-runs-on home)))

;; SIGUSR1 is 10 on Linux, 30 on macOS.
(define usr1-number
  (let-values ([(status output errors) (processes:run "perl" '("-MPOSIX" "-e" "print SIGUSR1"))])
    (string->number (utf8->string output))))

(test "at SIGUSR1, which no plugin handles, programs on pipes end with their groups, hung up first"
  (let-values ([(tuna r home) (start-tuna "terminated" "quitting/staying.ss" processes-test/quitting:kinds)])
    (processes:signal! tuna (processes:signal usr1))
    (check-equal? (list 'exit (- usr1-number)) (car (reverse (processes-test/recorder:wait-for-exit r))))
    (ended-kinds home '("staying" "leaving" "ignoring" "terminal"))
    (left-group-runs-on home)))

(test "at SIGKILL, programs on pipes end with their groups, hung up first"
  (let-values ([(tuna r home) (start-tuna "killed" "quitting/staying.ss" processes-test/quitting:kinds)])
    (processes:signal! tuna (processes:signal kill))
    (check-equal? '(exit -9) (car (reverse (processes-test/recorder:wait-for-exit r))))
    (ended-kinds home '("staying" "leaving" "ignoring" "terminal"))
    (left-group-runs-on home)))

(test "at exit, programs whose start is still under way, stopped or not, end with Tuna"
  (let ([home (string-append (getenv "HOME") "/starting")] [r (processes-test/recorder:make)])
    (test-runner:make-home! home "quitting/starting.ss")
    (processes:start (car (command-line)) '() (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r)
      (processes:options [directory home] [environment (test-runner:home-environment home)]))
    ;; Tuna may hang up a program before its shell has written anything,
    ;; so the programs are found by the files they name.
    (processes-test/recorder:wait-for-exit r)
    (test-runner:wait-until (lambda () (null? (processes-test/family:mentioning (string-append home "/"))))
      (lambda () (processes-test/family:mentioning (string-append home "/"))))))

(test "at exit, processes waits for programs still starting, for a second at most, and then warns that they may outlive Tuna"
  (let ([spawning (list 'starting)])
    (check-equal? '(started wait wait given-up given-up)
                  (list (processes-test/quitting:spawn-wait '() 5)
                        (processes-test/quitting:spawn-wait spawning 0)
                        (processes-test/quitting:spawn-wait spawning 999/1000)
                        (processes-test/quitting:spawn-wait spawning 1)
                        (processes-test/quitting:spawn-wait spawning 5)))))

(test "a watcher that has died is replaced at the next start, and the new one holds every group, so they end at SIGKILL"
  (let-values ([(tuna r home) (start-tuna "replaced" "quitting/replacing.ss" '("before" "after"))])
    (processes:signal! tuna (processes:signal kill))
    (check-equal? '(exit -9) (car (reverse (processes-test/recorder:wait-for-exit r))))
    (ended-kinds home '("before" "after"))))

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

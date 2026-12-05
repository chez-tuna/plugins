(import (tuna) (test) (test-runner) (processes) (processes-test holding))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (terminal))

;; The shell that waits for the Tuna says how it ended: dash "Killed",
;; macOS's sh "Killed: 9" with the command.
(define (said-killed? errors)
  (let ([n (string-length errors)])
    (let loop ([i 0])
      (and (<= (+ i 6) n) (or (string=? "Killed" (substring errors i (+ i 6))) (loop (+ i 1)))))))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (made-home name configuration)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home configuration)
    home))

(test "a terminal outlasts a restart with its program, and only each screen is kept, in a file only the user can read"
  (let ([home (made-home "restarted" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (passes "restart/second.ss" home)
    (let* ([root (string-append home "/.local/share/tuna/terminal")] [folders (directory-list root)])
      (check-equal? 1 (length folders))
      (let* ([folder (string-append root "/" (car folders))] [files (directory-list folder)])
        (check-equal? 2 (length files))
        (check-equal? '(#o600 #o600)
                      (map (lambda (file) (fxlogand #o777 (get-mode (string-append folder "/" file)))) files))))))

(test "a shell's terminal outlasts a SIGKILL of Tuna, as an uninterrupted run would show it"
  (let ([home (made-home "killed" "restart/killed-init.ss")])
    (let-values ([(status errors) (test-runner:run-file "restart/killed-first.ss" home)])
      (check-equal? 137 status)
      (check (said-killed? errors)))
    (passes "restart/killed-second.ss" home)))

(test "a shell whose holder is gone comes back as its screen and a new shell"
  (let ([home (made-home "fallback" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (let* ([programs (map (lambda (file) (call-with-input-file (string-append home "/" file) read)) '("shell-pid" "sleep-pid"))]
           [holders (map processes-test/holding:parent programs)])
      (for-each (lambda (holder) (processes-test/holding:kill! holder 9)) holders)
      (check (processes-test/holding:ended-within? (append programs holders) 3)))
    (passes "restart/fallback.ss" home)))

(define (run program . arguments)
  (let-values ([(status out err) (processes:run program arguments)])
    (check-equal? 0 status)))

(define (notes home)
  (let ([file (string-append home "/service-notes")])
    (if (file-exists? file)
        (call-with-input-file file (lambda (p) (let loop ([acc '()]) (let ([x (read p)]) (if (eof-object? x) (reverse acc) (loop (cons x acc)))))))
        '())))

;; A user unit is systemd's, which only Linux has.
(define systemd-test "a shell outlives a systemctl restart of the user unit Tuna runs in")

(if (processes:program-path "systemd-run")
    (test systemd-test
      (let* ([home (made-home "service" "restart/init.ss")]
             [unit (format "tuna-test-restart-~a" ((foreign-procedure "getpid" () int)))]
             [tuna (car (command-line))])
        (apply run "systemd-run" "--user" "--quiet" "--collect" (string-append "--unit=" unit) "-p" "MemoryMax=4G"
          (string-append "--working-directory=" home)
          (append
            (map (lambda (setting) (string-append "--setenv=" setting))
                 (append
                   (list (string-append "HOME=" home) (string-append "TMPDIR=" home "/tmp") "GIT_CONFIG_NOSYSTEM=1"
                         (string-append "XDG_CONFIG_HOME=" home "/.config") (string-append "XDG_DATA_HOME=" home "/.local/share")
                         (string-append "XDG_CACHE_HOME=" home "/.cache") (string-append "XDG_STATE_HOME=" home "/.local/state"))
                   (map (lambda (entry) (format "~a=~a" (car entry) (cdr entry)))
                        (filter (lambda (entry) (and (cdr entry) (member (car entry) '("TUNA_STORE" "TUNA_COMPILED" "TUNA_TESTS"))))
                                (test-runner:home-environment home)))))
            (list tuna (string-append "--test-file=" (test-runner:plugins-folder) "/terminal/tests/restart/service.ss"))))
        (test-runner:wait-until (lambda () (= 1 (length (notes home)))) (lambda () (notes home)))
        (run "systemctl" "--user" "restart" unit)
        (test-runner:wait-until (lambda () (= 2 (length (notes home)))) (lambda () (notes home)))
        (run "systemctl" "--user" "stop" unit)
        (let ([started (notes home)])
          (check-equal? 'started (car (car started)))
          (check-equal? (list 'reattached (cadr (car started))) (cadr started)))))
    (test-runner:skip-test systemd-test "no systemd-run to start a user unit with"))

(test "a terminal replays from the oldest output its holder kept when the screen saved is older"
  (let ([home (made-home "gap" "restart/gap-init.ss")])
    (let-values ([(status errors) (test-runner:run-file "restart/gap-first.ss" home)])
      (check-equal? 137 status)
      (check (said-killed? errors)))
    (passes "restart/gap-second.ss" home)))

(test "a terminal's screen is saved while it changes, not only at exit"
  (passes "restart/saving.ss" (string-append (getenv "HOME") "/saving")))

(test "input to a restored terminal before its program is reattached is refused, and the terminal kept"
  (let ([home (made-home "attaching" "restart/attaching-init.ss")])
    (passes "restart/attaching-first.ss" home)
    (passes "restart/attaching.ss" home)))

(test "a restored terminal killed before its program is reattached ends the program"
  (let ([home (made-home "attaching-killed" "restart/attaching-init.ss")])
    (passes "restart/attaching-first.ss" home)
    (passes "restart/attaching-killed.ss" home)))

(test "after a restart terminal:open finds the shells in their order of use"
  (let ([home (made-home "open" "restart/init.ss")])
    (passes "restart/open-first.ss" home)
    (passes "restart/open-second.ss" home)))

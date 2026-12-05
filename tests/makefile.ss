(import (tuna) (test) (test-runner) (plugins process))

;; A copy of the Makefile in a repository of its own, with a tuna that
;; prints how it was called, so only the choice the Makefile makes runs.
(define repo (string-append (getenv "HOME") "/repo"))

(define (sh script)
  (let-values ([(status output) (run-program "sh" (list "-c" script))])
    (values status output)))

(define (sh! script)
  (let-values ([(status output) (sh script)])
    (unless (eqv? status 0) (errorf 'sh "~a failed: ~a" script output))))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n) (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(define (in-repo command) (format "cd ~a && ~a" (shell-quote repo) command))

(define (git command)
  (in-repo (string-append "git -c user.name=Tuna -c user.email=tuna@example.org -c commit.gpgsign=false " command)))

;; make puts the variables given on its command line in the environment
;; of what it runs, so a suite run by make test-affected BASE=… hands the
;; copy a BASE.
(define (make-in-repo arguments)
  (sh (in-repo (string-append "env -u MAKEFLAGS -u MAKELEVEL -u MFLAGS -u BASE make -s TUNA=./tuna " arguments " 2>&1"))))

(sh! (format "mkdir -p ~a/plugins/kept/src ~a/tests && cp ~a ~a/"
       (shell-quote repo) (shell-quote repo)
       (shell-quote (string-append (path-parent (test-runner:plugins-folder)) "/Makefile")) (shell-quote repo)))
(sh! (in-repo "printf '#!/bin/sh\\necho \"tuna $*\"\\n' > tuna && chmod +x tuna && printf 'tuna\\n' > .gitignore"))
(sh! (in-repo "for f in plugins/kept/src/kept.sls tests/root.ss README.md init.example.ss; do echo \"; $f\" > $f; done"))
(sh! (git "init -q -b main"))
(sh! (git "add -A"))
(sh! (git "commit -q -m main"))
(sh! (git "checkout -q -b change"))

(test "make test runs the repository's own tests and every plugin's"
  (let-values ([(status output) (make-in-repo "test")])
    (check-equal? 0 status)
    (check-equal? "tuna --test tests plugins/kept\n" output)))

(test "make test-affected needs BASE"
  (let-values ([(status output) (make-in-repo "test-affected")])
    (check (not (eqv? 0 status)))
    (check (contains? output "make test-affected needs BASE"))))

(test "make test-affected runs every test after a change outside the plugins and tests, and says why"
  (sh! (in-repo "echo new > other.txt"))
  (let-values ([(status output) (make-in-repo "test-affected BASE=main")])
    (check-equal? 0 status)
    (check-equal? "every plugin test: other.txt changed since main\ntuna --test tests plugins/kept\n" output))
  (sh! (in-repo "rm other.txt")))

(test "make test-affected runs the affected tests after a committed change to a plugin, the repository's tests, the README and the example configuration"
  (sh! (in-repo "for f in plugins/kept/src/kept.sls tests/root.ss README.md init.example.ss; do echo changed >> $f; done"))
  (sh! (git "commit -q -a -m change"))
  (let-values ([(status output) (make-in-repo "test-affected BASE=main")])
    (check-equal? 0 status)
    (check-equal? "tuna --test --affected=main tests plugins/kept\n" output)))

(test "make test-affected with a BASE git does not know fails with git's message"
  (let-values ([(status output) (make-in-repo "test-affected BASE=no-such-base")])
    (check (not (eqv? 0 status)))
    (check (contains? output "no-such-base"))
    (check (not (contains? output "tuna --test")))))

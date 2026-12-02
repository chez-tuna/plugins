(import (tuna) (test) (test-runner) (processes) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(define (path name) (git-test/repositories:path name))

(git-test/repositories:sample! "repo")

(define (clone! url folder arguments)
  (let ([ended #f])
    (git:clone url folder arguments (lambda (command) (set! ended command)) (processes:options [directory (path "")]))
    (test-runner:wait-until (lambda () ended))
    ended))

(test "git:clone clones and logs its command in the new repository's log, as git:init does"
  (let* ([command (clone! (path "origin-repo.git") (path "copy") '("--no-tags"))] [copy (git:find-repository (path "copy"))])
    (check-equal? 0 (git:command-exit command))
    (check-equal? (list "clone" "--no-tags" "--" (path "origin-repo.git") (path "copy")) (git:command-arguments command))
    (check (memq command (git:commands copy)))))

(test "a clone git refuses ends with its exit and output, and is logged nowhere"
  (let ([command (clone! (path "missing.git") (path "nothing") '())])
    (check (not (eqv? 0 (git:command-exit command))))
    (check (> (string-length (git:command-output command)) 0))
    (check (not (file-exists? (path "nothing"))))))

(test "git:clone takes an absolute folder"
  (check-raises (test-runner:raised-with 'git:clone "not an absolute path") (git:clone "u" "relative" '() (lambda (c) (void)))))

(test "git:global-config reads the user's configuration, outside any repository"
  (git! "" "config" "--global" "tuna.test" "yes")
  (check-equal? "yes" (git:global-config "tuna.test"))
  (check-equal? #f (git:global-config "tuna.missing")))

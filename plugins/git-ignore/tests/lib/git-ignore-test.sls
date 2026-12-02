#!tuna
(import (options) (ask) (git) (git-status) (git-status-test) (git-test repositories))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (repository!)
  (git-test/repositories:run! "" "sh" "-c"
    (string-append
      "set -e\n"
      "git config --global user.name Tuna\n"
      "git config --global user.email tuna@example.org\n"
      "git init -q -b main repo\n"
      "cd repo\n"
      "echo a > a.txt; echo b > b.txt; git add .; git commit -qm Base\n"
      "mkdir build; echo o > build/out.o; echo d > debug.log; echo p > fix.patch\n"))
  (let ([repo (git:find-repository (git-status-test:path "repo"))])
    (git-status:show repo)
    (git-status-test:settle!)
    repo))

(options:set! ask:choice-reader git-status-test:choice-answer)
(options:set! ask:multiple-choice-reader git-status-test:multiple-choice-answer)

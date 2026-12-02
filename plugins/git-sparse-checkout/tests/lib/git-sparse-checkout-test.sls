#!tuna
(import (git) (git-status) (git-status-test) (git-test repositories))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (repository!)
  (git-test/repositories:run! "" "sh" "-c"
    (string-append
      "set -e\n"
      "git config --global user.name Tuna\n"
      "git config --global user.email tuna@example.org\n"
      "git init -q -b main repo\n"
      "cd repo\n"
      "mkdir -p lib src/deep\n"
      "echo a > a.txt; echo l > lib/l.txt; echo t > src/t.txt; echo s > src/deep/s.txt\n"
      "git add .; git commit -qm Base\n"))
  (let ([repo (git:find-repository (git-status-test:path "repo"))])
    (git-status:show repo)
    (git-status-test:settle!)
    repo))

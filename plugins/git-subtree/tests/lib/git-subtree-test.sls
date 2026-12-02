#!tuna
(import (git) (git-status) (git-status-test) (git-test repositories))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (out . arguments) (utf8->string (apply git! arguments)))

(define (repository!)
  (git-test/repositories:run! "" "sh" "-c"
    (string-append
      "set -e\n"
      "export GIT_AUTHOR_DATE=2026-01-01T12:00:00Z GIT_COMMITTER_DATE=2026-01-01T12:00:00Z\n"
      "git config --global user.name Tuna\n"
      "git config --global user.email tuna@example.org\n"
      "git init -q -b main other\n"
      "(cd other && echo o > o.txt && git add . && git commit -qm Other)\n"
      "git init -q -b main repo\n"
      "cd repo\n"
      "echo a > a.txt; git add a.txt; git commit -qm Base\n"
      "git remote add other \"$HOME/other\"\n"
      "git remote add origin \"$HOME/other\"\n"
      "git fetch -q other\n"))
  (let ([repo (git:find-repository (git-status-test:path "repo"))])
    (git-status:show repo)
    (git-status-test:settle!)
    repo))

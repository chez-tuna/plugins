#!tuna
(import (options) (ask) (git) (git-status) (git-status-test) (git-test repositories))

(define (repository!)
  (git-test/repositories:run! "" "sh" "-c"
    (string-append
      "set -e\n"
      "git config --global user.name Tuna\n"
      "git config --global user.email tuna@example.org\n"
      "git config --global init.defaultBranch main\n"
      "git config --global url.\"$HOME/origin.git\".insteadOf git@github.com:ada/proj.git\n"
      "git init -q -b main work\n"
      "(cd work && echo a > a.txt && mkdir -p src && echo s > src/s.txt && git add . && git commit -qm One && echo b > b.txt && git add . && git commit -qm Two)\n"
      "git clone -q --bare work origin.git\n"
      "git init -q --bare empty.git\n"
      "git init -q -b main repo\n"
      "(cd repo && echo r > r.txt && git add . && git commit -qm Repo)\n"))
  (let ([repo (git:find-repository (git-status-test:path "repo"))])
    (git-status:show repo)
    (git-status-test:settle!)
    repo))

(define (clone-of name) (git:find-repository (git-status-test:path name)))

(define (config name key)
  (let ([r (clone-of name)]) (and r (git:config r key))))

(options:set! ask:choice-reader git-status-test:choice-answer)
(options:set! ask:multiple-choice-reader git-status-test:multiple-choice-answer)

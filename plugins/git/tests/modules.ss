(import (tuna) (test) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(define (path name) (git-test/repositories:path name))

(test "git:modules gives the paths of the index's gitlinks, and nothing else"
  (git-test/repositories:run! "" "sh" "-c"
    (string-append
      "set -e\n"
      "git config --global protocol.file.allow always\n"
      "git config --global user.name Tuna\n"
      "git config --global user.email tuna@example.org\n"
      "git init -q -b main lib; (cd lib && echo l > l.txt && git add . && git commit -qm l)\n"
      "git init -q -b main repo; cd repo\n"
      "echo a > a.txt; mkdir -p deep; git add a.txt\n"
      "git submodule -q add \"$HOME/lib\" lib 2>/dev/null\n"
      "git submodule -q add \"$HOME/lib\" deep/two 2>/dev/null\n"
      "git commit -qm Base\n"))
  (let ([repo (git:find-repository (path "repo"))])
    (check-equal? '("deep/two" "lib") (git:modules repo))
    (git-test/repositories:run! "repo" "rm" "-rf" "lib")
    (check-equal? '("deep/two" "lib") (git:modules repo))
    (git! "repo" "rm" "-q" "--cached" "lib")
    (check-equal? '("deep/two") (git:modules repo))))

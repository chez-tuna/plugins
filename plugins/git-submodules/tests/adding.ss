(import (tuna) (test) (test-user) (test-runner) (git) (git-mode) (git-status) (git-submodules) (git-status-test)
        (git-submodules-test) (git-test repositories))

(define repo (git-submodules-test:repository!))

(define (path name) (git-submodules-test:path name))

(define (shape event) (if (eq? (car event) 'ended) (list 'ended (list-head (cadr event) 2)) event))

(test "o a refreshes once, after git submodule absorbgitdirs, never while it runs"
  (git-test/repositories:run! "" "sh" "-c" "git init -q -b main lib3 && cd lib3 && echo 3 > 3.txt && git add . && git commit -qm three")
  (git-status-test:record-refreshes!)
  (git-status-test:take-refreshes!)
  (git-status-test:answer! (path "lib3") (path "repo/lib3") "")
  (git-status-test:press! "o a")
  (git-status-test:take-asked!)
  (test-runner:wait-until (lambda () (member '(after) (git-status-test:refreshes))))
  (check-equal? '((ended ("submodule" "add")) (ended ("submodule" "absorbgitdirs")) (before #f) (after))
                (map shape (git-status-test:take-refreshes!))))

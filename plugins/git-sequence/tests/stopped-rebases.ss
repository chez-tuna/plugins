(import (tuna) (test) (test-user) (test-runner) (options) (modes) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-commit)
        (git-sequence) (transient-test) (git-status-test) (git-sequence-test) (git-test repositories))

(define repo (git-sequence-test:repository!))

(define git! git-sequence-test:git!)

(define start (git-sequence-test:hash "HEAD"))

(define (asked) (git-status-test:take-asked!))

(define (fresh!)
  (when (git:sequence-state repo) (git-sequence-test:fails! "rebase" "--abort"))
  (git-sequence-test:reset-to! repo start)
  (asked)
  (git-status-test:go-to! "Head:"))

(define (stopped) (git:sequence-stopped (git:sequence-state repo)))

;; A rebase started outside Tuna that stops to edit Edit x.
(define (stop-at-edit-x!)
  (git-test/repositories:run! "repo" "sh" "-c" "GIT_SEQUENCE_EDITOR='sed -i.bak 1s/^pick/edit/' git rebase -q -i HEAD~2")
  (git-sequence-test:refresh! repo))

(test "r s skips the commit the rebase stopped at, which stops at the next conflict"
  (fresh!)
  (git-sequence-test:fails! "rebase" "other")
  (git-sequence-test:refresh! repo)
  (check-equal? (git-sequence-test:hash "main~4") (stopped))
  (git-status-test:press! "r")
  (git-status-test:press! "s")
  (test-runner:wait-until (lambda () (let ([s (git:sequence-state repo)]) (and s (equal? (git:sequence-stopped s) (git-sequence-test:hash "main~3"))))))
  (check-equal? '("rebase" "--skip") (git:command-arguments (car (reverse (git:commands repo))))))

(test "r e opens the stopped rebase's todo again; C-c C-c gives it back to git"
  (git-status-test:press! "r")
  (git-status-test:press-done! "e")
  (let ([b (git-status-test:wait-until-shown "git-rebase-todo")])
    (check-equal? git-sequence:todo-mode (modes:major-mode b))
    (git-status-test:press-done! "C-c C-c")
    (test-runner:wait-until (lambda () (git:command-exit (car (reverse (git:commands repo))))))
    (check-equal? '("rebase" "--edit-todo") (git:command-arguments (car (reverse (git:commands repo)))))
    (check (git:sequence-state repo))))

(test "r r with changes staged, the rebase's original HEAD published, asks amend-published; n leaves the rebase stopped"
  (fresh!)
  (options:set! git-commit:published-branches '("origin/main"))
  (git! "push" "-q" "-f" "origin" "HEAD:main")
  (git! "fetch" "-q" "origin")
  (stop-at-edit-x!)
  (git-test/repositories:write-file! "repo/n.txt" "amended\n")
  (git! "add" "n.txt")
  (git-sequence-test:refresh! repo)
  (git-status-test:answer! #f)
  (check-equal? '("Abort") (git-status-test:press-reporting-messages! "r r"))
  (check-equal? '("This commit has already been published to origin/main.\nDo you really want to modify it? ") (asked))
  (check (git:sequence-state repo)))

(test "C-u before r continues reusing the message as it is, with no message buffer"
  (git-status-test:answer! #t)
  (git-status-test:press! "r")
  (git-status-test:press! "C-u r")
  (check-equal? '("This commit has already been published to origin/main.\nDo you really want to modify it? ") (asked))
  (test-runner:wait-until (lambda () (not (git:sequence-state repo))))
  (check-equal? "Polish x\nEdit x\nAdd x\n" (git-sequence-test:out "log" "--format=%s" "-3"))
  (check-equal? "amended\n" (git-sequence-test:out "show" "HEAD~:n.txt"))
  (check-equal? "*git: repo*" (git-status-test:shown-buffer))
  (options:unset! git-commit:published-branches)
  (git! "push" "-q" "-f" "origin" (string-append (git-sequence-test:hash "main~5") ":main"))
  (git! "fetch" "-q" "origin"))

(import (tuna) (test) (test-user) (options) (ask) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-status-test)
        (git-test repositories))

(define git! git-test/repositories:git!)

(git-test/repositories:rewriting! "repo")

(define repo (git:find-repository (git-status-test:path "repo")))

(git-status:show repo)
(git-status-test:settle!)

(define (commit name) (car (git:output-lines (git:query repo (list "rev-parse" name)))))

;; The question, its candidates and its default, answered with ANSWER.
(define (asking answer thunk)
  (let ([seen #f])
    (options:set! ask:line-with-candidates-reader
      (lambda (q candidates default) (set! seen (list q candidates default)) answer))
    (let ([result (views:call-with-view (git-status-test:view) thunk)])
      (options:unset! ask:line-with-candidates-reader)
      (list result seen))))

(define (default-of thunk) (caddr (cadr (asking "" thunk))))

(define (on-row! text)
  (ui:show-section! (git-status-test:view) (or (git-status-test:section '(unpushed . "@{upstream}")) (git-status-test:section '(recent . #f))))
  (git-status-test:go-to! text))

(test "on the Merge: line, the upstream branch is the default; the current branch is no candidate, and an empty answer takes the default"
  (git-status-test:go-to! "Merge:")
  (let ([r (asking "" (lambda () (git-mode:read-other-branch-or-commit "Merge")))])
    (check-equal? "origin/main" (car r))
    (check-equal? "Merge (default origin/main): " (car (cadr r)))
    (check-equal? '("clean" "other" "origin/main") (cadr (cadr r)))))

(test "on the Unmerged into heading, the range's end, abbreviated, is the default"
  (git-status-test:go-to! "Unmerged into")
  (check-equal? "origin/main" (default-of (lambda () (git-mode:read-other-branch-or-commit "Merge")))))

(test "on a commit row with no branch at it, the commit's hash is the default; on the current branch's own row, the previous branch"
  (on-row! "Edit x")
  (check-equal? (commit "HEAD~") (default-of (lambda () (git-mode:read-other-branch-or-commit "Merge"))))
  (on-row! "Polish x")
  (check-equal? "clean" (default-of (lambda () (git-mode:read-other-branch-or-commit "Merge")))))

(test "a commit another branch points at is named by that branch, and an excluded name is not offered"
  (git! "repo" "branch" "at-edit" "HEAD~")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (on-row! "Edit x")
  (check-equal? "at-edit" (default-of (lambda () (git-mode:read-other-branch-or-commit "Merge"))))
  (let ([r (asking "" (lambda () (git-mode:read-other-branch-or-commit "Rebase" "at-edit" "other")))])
    (check-equal? '("Rebase (default main): " ("clean" "main" "other" "origin/main")) (list (car (cadr r)) (cadr (cadr r)))))
  (git! "repo" "branch" "-D" "at-edit")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(test "with HEAD detached, the commit at point that is HEAD's is no default; the secondary default is"
  (git! "repo" "checkout" "-q" "--detach")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (on-row! "Polish x")
  (check-equal? "fallback" (default-of (lambda () (git-mode:read-other-branch-or-commit "Merge" #f "fallback"))))
  (git! "repo" "checkout" "-q" "main")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(test "git-mode:read-other-branches-or-commits splits the answer at commas"
  (git-status-test:go-to! "Merge:")
  (check-equal? '("other" "clean") (car (asking "other,clean" (lambda () (git-mode:read-other-branches-or-commits "Merge")))))
  (check-equal? '("origin/main") (car (asking "" (lambda () (git-mode:read-other-branches-or-commits "Merge"))))))

(test "git-mode:read-branch-or-commit offers the commit at point among the refs and HEAD, and defaults to the branch, else the commit, else the current branch"
  (on-row! "Edit x")
  (let ([r (asking "" (lambda () (git-mode:read-branch-or-commit "Reset main to")))])
    (check-equal? (commit "HEAD~") (car r))
    (check-equal? (list (commit "HEAD~") "clean" "main" "other" "origin/main" "HEAD") (cadr (cadr r))))
  (on-row! "Polish x")
  (check-equal? "main" (default-of (lambda () (git-mode:read-branch-or-commit "Reset main to"))))
  (git-status-test:go-to! "Head:")
  (check-equal? "main" (default-of (lambda () (git-mode:read-branch-or-commit "Reset main to")))))

(test "git-mode:read-other-local-branch offers local branches but the current one, by default the previous branch"
  (git! "repo" "checkout" "-q" "clean")
  (git! "repo" "checkout" "-q" "main")
  (git-status-test:go-to! "Merge:")
  (let ([seen #f])
    (options:set! ask:choice-reader (lambda (q choices) (set! seen (list q (map car choices))) (cdar choices)))
    (check-equal? "clean" (views:call-with-view (git-status-test:view) (lambda () (git-mode:read-other-local-branch "Absorb branch"))))
    (options:unset! ask:choice-reader)
    (check-equal? '("Absorb branch (default clean): " ("clean" "other")) seen)))

(test "an empty answer with no default raises Nothing selected"
  (git! "" "init" "-q" "-b" "main" "bare")
  (let ([fresh (git:find-repository (git-status-test:path "bare"))])
    (git-status:show fresh)
    (git-status-test:settle!)
    (check-raises (lambda (c) (equal? "Nothing selected" (condition-message c)))
                  (asking "" (lambda () (git-mode:read-other-branch-or-commit "Merge"))))
    (git-status:show repo)
    (git-status-test:settle!)))

(define (word typed default)
  (options:set! ask:line-reader (lambda (q d) typed))
  (let ([result (guard (c [(error? c) (list (condition-who c) (condition-message c))]) (git-mode:read-word "Name" default))])
    (options:unset! ask:line-reader)
    result))

(test "git-mode:read-word trims the answer, takes the default for an empty one, and refuses empty input and inner whitespace"
  (check-equal? "topic" (word "  topic " #f))
  (check-equal? "main" (word "" "main"))
  (check-equal? '(git-mode:read-word "Need non-empty input") (word "  " #f))
  (check-equal? '(git-mode:read-word "Input contains whitespace") (word "two words" #f)))

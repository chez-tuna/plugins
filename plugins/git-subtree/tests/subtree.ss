(import (tuna) (test) (test-user) (test-runner) (options) (git) (git-mode) (git-status) (git-subtree) (transient-test)
        (git-status-test) (git-subtree-test) (git-test repositories))

(define repo (git-subtree-test:repository!))

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(define (said) (git-status-test:take-said!))

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define (root) (git:repository-root repo))

(test "O shows the subtree menu: Import and Export"
  (git-status-test:press! "O")
  (check-equal? '("Subtree" ("Subtree actions" ("i" "Import") ("e" "Export"))) (transient-test:menu))
  (git-status-test:press! "i")
  (check-equal? '(("Arguments" ("- P" "Prefix" "--prefix=") ("- m" "Message" "--message=") ("- s" "Squash" "--squash"))
                  ("Subtree import actions" ("a" "Add") ("c" "Add commit") ("m" "Merge") ("f" "Pull")))
                (transient-test:menu))
  (git-status-test:press! "C-g C-g")
  (git-status-test:press! "O e")
  (check-equal? '(("Arguments" ("- P" "Prefix" "--prefix=") ("- a" "Annotate" "--annotate=") ("- b" "Branch" "--branch=")
                               ("- o" "Onto" "--onto=") ("- i" "Ignore joins" "--ignore-joins") ("- j" "Rejoin" "--rejoin"))
                  ("Subtree export actions" ("p" "Push") ("s" "Split")))
                (transient-test:menu))
  (git-status-test:press! "C-g C-g"))

(test "O i a asks the prefix from the root, the repository among the remotes, then a ref of it, and runs git subtree add"
  (git-status-test:take-folders!)
  (said)
  (answer! (string-append (root) "vendor") "other" "refs/heads/main")
  (git-status-test:press! "O i a")
  (check-equal? '("Add subtree: " "From repository: " "Ref: ") (asked))
  (check-equal? (list (root)) (git-status-test:take-folders!))
  (check-equal? '("Determining available refs..." "Determining available refs...done" "Git finished") (said))
  (check-equal? '("subtree" "add" "--prefix=vendor" "other" "refs/heads/main") (last-command))
  (check-equal? "o\n" (git-status-test:read-file "repo/vendor/o.txt")))

(test "a prefix outside the repository is refused"
  (answer! (git-status-test:path "elsewhere"))
  (check-equal? (list (list 'git-subtree (string-append (git-status-test:path "elsewhere") " isn't inside the repository at " (root))))
                (git-status-test:press-reporting! "O i a"))
  (asked))

(test "the prefix set in the menu is not asked; O i -P m asks the commit and merges it into the subtree"
  (git-test/repositories:git! "other" "commit" "-q" "--allow-empty" "-m" "More")
  (git-subtree-test:git! "fetch" "-q" "other")
  (answer! (string-append (root) "vendor") "other/main")
  (git-status-test:press! "O i - P m")
  (check-equal? '("Prefix: " "Commit: ") (asked))
  (check-equal? '("subtree" "merge" "--prefix=vendor" "other/main") (last-command)))

(test "O i c adds a commit as a subtree; O i f pulls a ref of a repository into one, with the menu's other arguments"
  (answer! (string-append (root) "again") "other/main")
  (git-status-test:press! "O i c")
  (check-equal? '("Add subtree: " "Commit: ") (asked))
  (check-equal? '("subtree" "add" "--prefix=again" "other/main") (last-command))
  (answer! (string-append (root) "again") "" (string-append (root) "again") "other" "refs/heads/main")
  (check-equal? '((git-subtree "Nothing selected")) (git-status-test:press-reporting! "O i f"))
  (check-equal? '("Pull into subtree: " "From repository: ") (asked))
  (git-subtree-test:git! "config" "branch.main.remote" "other")
  (git-status-test:press! "O i - s f")
  (check-equal? '("Pull into subtree: " "From repository (default other): " "Ref: ") (asked))
  (check-equal? '("subtree" "pull" "--prefix=again" "--squash" "other" "refs/heads/main") (last-command)))

(test "O e s splits a subtree's history; O e p asks where to push it"
  (answer! (string-append (root) "vendor") "HEAD")
  (git-status-test:press! "O e s")
  (check-equal? '("Split subtree: " "Commit: ") (asked))
  (check-equal? '("subtree" "split" "--prefix=vendor" "HEAD") (last-command))
  (answer! (string-append (root) "vendor") "other" "split")
  (git-status-test:press! "O e - j p")
  (check-equal? '("Push subtree: " "To repository (default other): " "To reference: ") (asked))
  (check-equal? '("subtree" "push" "--prefix=vendor" "--rejoin" "other" "split") (last-command)))

(test "the dispatch menu lists O Subtree"
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:press! "?")
  (let ([groups (cdr (transient-test:menu))])
    (check (member '("O" "Subtree") (apply append (map (lambda (g) (if (string? (car g)) (cdr g) g)) groups)))))
  (git-status-test:press! "C-g"))

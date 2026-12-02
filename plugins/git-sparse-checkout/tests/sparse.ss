(import (tuna) (test) (test-user) (test-runner) (options) (hooks) (ask) (git) (git-mode) (git-status) (git-sparse-checkout)
        (transient-test) (git-status-test) (git-sparse-checkout-test) (git-test repositories))

(define repo (git-sparse-checkout-test:repository!))

(define git! git-sparse-checkout-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(define (said) (git-status-test:take-said!))

(define (commands-since n) (map git:command-arguments (list-tail (git:commands repo) n)))

(define (count) (length (git:commands repo)))

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define offered '())

(let ([read (ask:line-with-candidates-reader)])
  (options:set! ask:line-with-candidates-reader (lambda (q candidates default) (set! offered candidates) (read q candidates default))))

(define (reset!)
  (git! "sparse-checkout" "disable")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(test "> on a whole tree offers the sparse index, Enable, Set and Add"
  (git-status-test:press! ">")
  (check-equal? '("Sparse checkout" ("Arguments for enabling" ("- i" "Use sparse index" "--sparse-index"))
                  ("Actions" ("e" "Enable sparse checkout") ("s" "Set directories") ("a" "Add directories")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "> e runs git sparse-checkout set --cone, with the menu's arguments"
  (git-status-test:press! "> - i e")
  (check-equal? '("sparse-checkout" "set" "--cone" "--sparse-index") (last-command))
  (check (not (file-exists? (git-status-test:path "repo/lib/l.txt")))))

(test "> on a sparse tree offers Disable, Reapply, Set and Add"
  (git-status-test:press! ">")
  (check-equal? '("Sparse checkout" ("Actions" ("d" "Disable sparse checkout") ("r" "Reapply rules") ("s" "Set directories") ("a" "Add directories")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "> d disables the sparse checkout; > r reapplies the rules"
  (git-status-test:press! "> r")
  (check-equal? '("sparse-checkout" "reapply") (last-command))
  (git-status-test:press! "> d")
  (check-equal? '("sparse-checkout" "disable") (last-command))
  (check (file-exists? (git-status-test:path "repo/lib/l.txt"))))

(test "> s on a whole tree asks the folders among HEAD's, makes the tree sparse in cone mode, waiting, then sets them"
  (reset!)
  (answer! "src/deep/")
  (let ([n (count)])
    (git-status-test:press! "> s")
    (check-equal? '("Include these directories: ") (asked))
    (check-equal? '("lib/" "src/" "src/deep/") offered)
    (check-equal? '(("sparse-checkout" "set" "--cone") ("sparse-checkout" "set" "src/deep/")) (commands-since n)))
  (check (file-exists? (git-status-test:path "repo/src/deep/s.txt")))
  (check (not (file-exists? (git-status-test:path "repo/lib/l.txt")))))

(test "> a asks among the folders not yet included and adds those given, several separated by commas"
  (answer! "lib/")
  (git-status-test:press! "> a")
  (check-equal? '("Add these directories: ") (asked))
  (check-equal? '("lib/" "src/") offered)
  (check-equal? '("sparse-checkout" "add" "lib/") (last-command))
  (check (file-exists? (git-status-test:path "repo/lib/l.txt"))))

(hooks:add! git-status:headers git-sparse-checkout:header 40)

(test "with git-sparse-checkout:header added, the status buffer says which folders the sparse tree holds"
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (check (member "Sparse!   2 directories" (git-status-test:status)))
  (git! "sparse-checkout" "set" "src/deep")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (check (member "Sparse!   src/deep/" (git-status-test:status)))
  (git! "sparse-checkout" "set")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (check (member "Sparse!   top-level directory" (git-status-test:status))))

(test "> s on a sparse tree not in cone mode says it needs cone mode, after the question"
  (git! "sparse-checkout" "set" "--no-cone" "/a.txt")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (answer! "lib/")
  (let ([n (count)])
    (check-equal? '((git-sparse-checkout "Sparse checkout needs cone mode")) (git-status-test:press-reporting! "> s"))
    (check-equal? '("Include these directories: ") (asked))
    (check-equal? '() (commands-since n))))

(test "an enable git refuses stops before the folders are set"
  (reset!)
  (git-test/repositories:write-file! "repo/.git/index.lock" "")
  (said)
  (answer! "lib/")
  (let ([n (count)])
    (git-status-test:press! "> s")
    (asked)
    (check-equal? '(("sparse-checkout" "set" "--cone")) (commands-since n)))
  (check (exists (lambda (s) (git-status-test:contains? s "Git error")) (said)))
  (delete-file (git-status-test:path "repo/.git/index.lock")))

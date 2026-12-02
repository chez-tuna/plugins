(import (tuna) (test) (test-user) (test-runner) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-apply)
        (git-sequence) (transient-test) (git-status-test) (git-sequence-test) (git-test repositories))

(define repo (git-sequence-test:repository!))

(test "the dispatch menu offers Apply, Merge, Rebase, Revert and Reset"
  (git-status-test:press! "?")
  (let ([entries (apply append (map cdr (cdr (transient-test:menu))))])
    (for-each (lambda (e) (check (member e entries)))
              '(("A" "Apply") ("m" "Merge") ("r" "Rebase") ("V" "Revert") ("X" "Reset"))))
  (git-status-test:press! "C-g"))

(test "a and v outside a change apply and reverse a commit asked for; E is undefined"
  (git-status-test:go-to! "Head:")
  (git-status-test:answer! "clean")
  (git-status-test:press! "a")
  (check-equal? '("Apply changes from commit (default clean): ") (git-status-test:take-asked!))
  (check-equal? "A  h.txt\n" (git-status-test:short "repo"))
  (git-sequence-test:git! "reset" "-q" "--hard")
  (git-sequence-test:refresh! repo)
  (check-equal? '("E is undefined") (git-status-test:press-reporting-messages! "E")))

(test "a and v on a change are git-apply's, as section keymaps win; e outside a conflicted file says Nothing to resolve here"
  (git-test/repositories:write-file! "repo/x.txt" "changed\n")
  (git-sequence-test:refresh! repo)
  (git-status-test:go-to-section! '(file . "x.txt") '(unstaged . #f))
  (check-equal? '((git-apply:apply "Change is already in the working tree")) (git-status-test:press-reporting! "a"))
  (check-equal? '(git-apply:reverse) (map car (git-status-test:press-reporting! "v")))
  (git-status-test:go-to! "Head:")
  (check-equal? '((git-apply:merge-view "Nothing to resolve here")) (git-status-test:press-reporting! "e"))
  (git-sequence-test:git! "checkout" "--" "x.txt")
  (git-sequence-test:refresh! repo))

(test "TAB on a sequence's heading hides its rows and shows them again"
  (git-sequence-test:fails! "cherry-pick" "other")
  (git-sequence-test:refresh! repo)
  (let ([join (string-append "join " (git-sequence-test:short-hash "other") " Other")])
    (check (member join (git-status-test:status)))
    (git-status-test:go-to! "Cherry Picking")
    (git-status-test:press! "TAB")
    (check (not (member join (git-status-test:status))))
    (git-status-test:press! "TAB")
    (check (member join (git-status-test:status))))
  (git-sequence-test:git! "cherry-pick" "--abort")
  (git-sequence-test:refresh! repo))

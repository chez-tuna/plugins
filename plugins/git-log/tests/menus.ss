(import (tuna) (test) (test-user) (test-runner) (options) (tables) (buffers) (views) (layout) (minibuffer) (completion) (transient) (ui) (git) (git-mode)
        (git-diff) (git-status) (git-log) (transient-test) (git-log-test) (git-status-test))

(define repo (git-log-test:repository! "repo" 3))

(define (headings) (map (lambda (g) (if (string? (car g)) (car g) #f)) (cdr (transient-test:menu))))

(define (group heading) (cdr (assoc heading (cdr (transient-test:menu)))))

(define (keys-of heading) (map car (group heading)))

(test "l shows the log menu: its argument groups, then Log, Reflog and Other, at level 4"
  (git-status-test:press! "l")
  (check-equal? '("Commit limiting" "History simplification" "Commit ordering" "Formatting" "Log" "Reflog" "Other") (headings))
  (check-equal? '("- n" "- A" "- F" "- G" "- S" "- L") (keys-of "Commit limiting"))
  (check-equal? '("- D" "- -" "- f") (keys-of "History simplification"))
  (check-equal? '("- o" "- r") (keys-of "Commit ordering"))
  (check-equal? '("- g" "- c" "- d" "= S" "- h" "- p" "- s") (keys-of "Formatting"))
  (check-equal? '(("l" "current") ("o" "other") ("u" "related") ("L" "local branches") ("b" "all branches") ("a" "all references"))
                (group "Log"))
  (check-equal? '(("r" "current") ("O" "other") ("H" "HEAD")) (group "Reflog"))
  (check-equal? '(("s" "shortlog")) (group "Other"))
  (git-status-test:press! "C-g"))

(test "its arguments start from git-log:arguments: the graph in colour, 256 commits, ref names"
  (git-status-test:press! "l")
  (check-equal? '(("- g" "Show graph" "*--graph") ("- c" "Show graph in color" "*--color") ("- d" "Show refnames" "*--decorate"))
                (list-head (group "Formatting") 3))
  (check-equal? '("- n" "Limit number of commits" "*-n256") (car (group "Commit limiting")))
  (git-status-test:press! "C-g"))

(test "C-x l 7 shows the level 6 and 7 entries: since, until, case, invert, merges, first parent, simplification, matching refs"
  (test-user:press! "l C-x l")
  (test-user:type! "7")
  (git-status-test:press! "RET")
  (check-equal? '("- n" "- A" "= s" "= u" "- F" "- i" "- I" "- G" "- S" "- L" "= m" "= p") (keys-of "Commit limiting"))
  (check-equal? '("- D" "- -" "- f" "/ s" "/ d" "/ a" "/ f" "/ m") (keys-of "History simplification"))
  (check-equal? '("l" "o" "u" "L" "b" "a" "B" "T") (keys-of "Log"))
  (test-user:press! "C-x l")
  (test-user:type! "4")
  (git-status-test:press! "RET C-g"))

(test "the l entry is current, or HEAD on a detached HEAD"
  (git-log-test:git! "repo" "checkout" "-q" "--detach")
  (git-status-test:press! "l")
  (check-equal? '("l" "HEAD") (car (group "Log")))
  (git-status-test:press! "C-g")
  (git-log-test:git! "repo" "checkout" "-q" "main"))

(test "- o cycles the order among topo, author-date and date, then none"
  (git-status-test:press! "l - o")
  (check-equal? '("- o" "Order commits by" "*--[topo|author-date|date]-order") (car (group "Commit ordering")))
  (git-status-test:press! "- o - o - o")
  (check-equal? '("- o" "Order commits by" "--[topo|author-date|date]-order") (car (group "Commit ordering")))
  (git-status-test:press! "C-g"))

(test "- n reads a number, the limit; - A reads an author among the repository's, - F a pattern"
  (git-status-test:press! "l - n")
  (git-log-test:answer! "12")
  (git-status-test:press! "- n")
  (check-equal? '("- n" "Limit number of commits" "*-n12") (car (group "Commit limiting")))
  (git-log-test:answer! "Tuna <tuna@example.org>")
  (git-status-test:press! "- A")
  (check-equal? '("Limit number of commits: " "Limit to author: ") (git-log-test:take-asked!))
  (check-equal? '("- A" "Limit to author" "*--author=Tuna <tuna@example.org>") (cadr (group "Commit limiting")))
  (git-status-test:press! "C-g"))

(test "the dispatch menu offers l Log, L Log (change) and Y Cherries; l, L and Y are bound in Git buffers"
  (git-status-test:press! "?")
  (let ([entries (apply append (map cdr (cdr (transient-test:menu))))])
    (check (member '("l" "Log") entries))
    (check (member '("L" "Log (change)") entries))
    (check (member '("Y" "Cherries") entries)))
  (git-status-test:press! "C-g")
  (check-equal? (list git-log:show-menu git-log:show-section-arguments-menu git-log:cherry)
                (map (lambda (k) (tables:ref git-mode:keymap k #f)) '("l" "L" "Y"))))

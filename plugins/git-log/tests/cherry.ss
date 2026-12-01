(import (tuna) (test) (test-user) (test-runner) (git-test repositories) (commands) (options) (hooks) (tables) (buffers) (views) (layout) (modes) (ui) (git)
        (git-mode) (git-diff) (git-status) (git-log) (transient-test) (git-log-test) (git-status-test))

(define repo (git-log-test:repository! "repo" 3))

(define status-view (git-status-test:view))

(define (back-to-status!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(define (s r) (git-log-test:short "repo" r))

(test "Y asks Cherry head, default the current branch, then Cherry upstream, default its upstream, and shows *git-cherry: NAME*"
  (git-log-test:take-asked!)
  (git-log-test:answer! "" "")
  (git-status-test:press! "Y")
  (check-equal? '("Cherry head (default main): " "Cherry upstream (default origin/main): ") (git-log-test:take-asked!))
  (check-equal? "*git-cherry: repo*" (git-log-test:shown))
  (check-equal? '(git-log:cherry-mode git-mode:mode ui:section-mode modes:special)
                (modes:ancestry (modes:major-mode (views:buffer (git-status-test:view)))))
  (check-equal? (list "Head:     main long" "Upstream: origin/main First commit" "Cherry commits (2)"
                      (string-append "+ " (s "main") " long") (string-append "+ " (s "main~1") " Second commit"))
                (git-log-test:rows)))

(test "the Upstream line shows even for a head with no upstream; a commit with an equivalent upstream is -"
  (git-test/repositories:run! "repo" "sh" "-c"
    "git worktree add -q ../picked -b picked main~1 && cd ../picked && git cherry-pick develop~1 >/dev/null && cd - >/dev/null && git worktree remove ../picked")
  (back-to-status!)
  (git-log-test:answer! "develop" "picked")
  (git-status-test:press! "Y")
  (check-equal? "Upstream: picked Develop work" (cadr (git-log-test:rows)))
  (check (member (string-append "- " (s "develop~1") " Develop work") (git-log-test:rows))))

(test "with no cherries there is no Cherry commits section; git-log:cherry-sections entries follow"
  (let ([add (lambda (repository head upstream) (list (ui:section '((type . extra) (value . #f)) "Extra")))])
    (hooks:add! git-log:cherry-sections add)
    (back-to-status!)
    (git-log-test:answer! "feature" "develop")
    (git-status-test:press! "Y")
    (hooks:remove! git-log:cherry-sections add)
    (check-equal? '("Head:     feature Rename f.txt to feature.txt" "Upstream: develop Merge branch 'feature' into develop" "Extra")
                  (list-head (git-log-test:rows) 3))))

(test "RET on a cherry shows its commit; L is the margin menu; the margin shows author and date"
  (back-to-status!)
  (git-log-test:answer! "" "")
  (git-status-test:press! "Y")
  (git-status-test:go-to! "Second commit")
  (git-status-test:press! "RET")
  (check-equal? "*git-revision: repo*" (git-log-test:shown))
  (back-to-status!)
  (git-log-test:answer! "" "")
  (git-status-test:press! "Y")
  (git-status-test:press! "L")
  (check-equal? '(("Margin" ("L" "Toggle visibility") ("l" "Cycle style") ("d" "Toggle details"))) (transient-test:menu))
  (git-status-test:press! "C-g")
  (check-equal? '(author shown) (list-sort (lambda (a b) (string<? (symbol->string a) (symbol->string b)))
                                           (enum-set->list (git-mode:margin-settings-parts (tables:ref git-mode:margins git-log:cherry-mode #f))))))

(test "l s shows the shortlog menu, number and summary on; s since asks, default the tag at HEAD, and shows *git-shortlog: NAME*, selected"
  (back-to-status!)
  (git-log-test:git! "repo" "tag" "v9" "main~1")
  (git-status-test:press! "l s")
  (check-equal? '("Shortlog" ("Arguments" ("- n" "Sort by number of commits" "*--numbered") ("- s" "Show commit count summary only" "*--summary")
                              ("- e" "Show email addresses" "--email") ("- g" "Group commits by" "--group="))
                  ("Shortlog" ("s" "since") ("r" "range")))
                (transient-test:menu))
  (git-log-test:take-asked!)
  (git-log-test:answer! "main")
  (git-status-test:press! "r")
  (check-equal? '("Shortlog for revision or range: ") (git-log-test:take-asked!))
  (git-log-test:git! "repo" "tag" "v10" "main")
  (back-to-status!)
  (git-log-test:answer! "")
  (git-status-test:press! "l s s")
  (check-equal? '("Shortlog since (default v10): ") (git-log-test:take-asked!))
  (check-equal? "*git-shortlog: repo*" (git-log-test:shown)))

(test "the range a shortlog reads goes to git shortlog"
  (back-to-status!)
  (git-log-test:answer! "main~1..main")
  (git-status-test:press! "l s r")
  (check-equal? '("     1\tTuna") (git-log-test:rows)))

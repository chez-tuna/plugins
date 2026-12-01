(import (tuna) (test) (test-user) (test-runner) (commands) (options) (tables) (buffers) (views) (layout) (modes) (ui) (git) (git-mode)
        (git-diff) (git-status) (git-log) (transient-test) (git-log-test) (git-status-test))

(define repo (git-log-test:repository! "repo" 3))

(define status-view (git-status-test:view))

(define (back-to-status!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(define (headings) (map (lambda (g) (if (string? (car g)) (car g) #f)) (cdr (transient-test:menu))))

(define (group heading) (cdr (assoc heading (cdr (transient-test:menu)))))

(define (local-arguments) (buffers:with-buffer (views:buffer (git-status-test:view)) (git-log:arguments)))

(define (margins) (test-user:elements (test-user:screen) "git-mode-margin"))

(define (margin-texts)
  (map (lambda (m) (map test-user:element-text (append (test-user:elements m "git-mode-margin-author") (test-user:elements m "git-mode-margin-date")
                                                      (test-user:elements m "git-mode-margin-files"))))
       (margins)))

(test "L in a log shows the argument groups from the buffer's arguments, then Refresh, Margin and Toggle"
  (git-status-test:press! "l l")
  (git-status-test:press! "L")
  (check-equal? '("Commit limiting" "History simplification" "Commit ordering" "Formatting" "Refresh" "Margin" "Toggle") (headings))
  (check-equal? '(("g" "buffer") ("s" "buffer and set defaults")) (group "Refresh"))
  (check-equal? '(("L" "Toggle visibility") ("l" "Cycle style") ("d" "Toggle details") ("x" "Toggle shortstat")) (group "Margin"))
  (check-equal? '(("b" "buffer lock")) (group "Toggle"))
  (git-status-test:press! "C-g"))

(test "L g sets the menu's arguments as the buffer's and refreshes it; the session's stay"
  (git-status-test:press! "L - g g")
  (check-equal? '() (git-log-test:graph-rows))
  (check (not (member "--graph" (local-arguments))))
  (check (member "--graph" (git-log:arguments)))
  (git-status-test:press! "L")
  (check-equal? '("- g" "Show graph" "--graph") (car (group "Formatting")))
  (git-status-test:press! "C-g"))

(test "L s also sets git-log:arguments for the session"
  (git-status-test:press! "L - g s")
  (check (pair? (git-log-test:graph-rows)))
  (git-status-test:press! "L - c s")
  (check (not (member "--color" (git-log:arguments))))
  (options:unset! git-log:arguments))

(test "a log's margin shows each row's author and age"
  (check-equal? '("Tuna" "Tuna" "Tuna") (map car (list-head (margin-texts) 3)))
  (git-status-test:press! "L L")
  (check-equal? '() (margins))
  (git-status-test:press! "L C-g"))

(test "with git-mode:margin-committer-date? the margin shows the committer date"
  (git-log-test:git! "repo" "-c" "user.name=Tuna" "-c" "user.email=tuna@example.org" "commit" "-q" "--allow-empty" "-m" "dated"
                     "--date=2020-01-01T00:00:00")
  (back-to-status!)
  (git-status-test:press! "l l")
  (check (git-status-test:contains? (cadr (car (margin-texts))) "year"))
  (options:set! git-mode:margin-committer-date? #t)
  (git-status-test:press! "g")
  (check (not (git-status-test:contains? (cadr (car (margin-texts))) "year")))
  (options:unset! git-mode:margin-committer-date?)
  (git-log-test:git! "repo" "reset" "-q" "--soft" "HEAD~1"))

(test "L in the status buffer shows the commit lists' arguments, Refresh and Margin with x; the lists start with no graph and a hidden margin"
  (back-to-status!)
  (ui:show-section! status-view (git-status-test:section '(unpushed . "@{upstream}")))
  (check-equal? '() (git-log-test:graph-rows))
  (check-equal? '() (margins))
  (git-status-test:press! "L")
  (check-equal? '("Arguments" "Refresh" "Margin") (headings))
  (check-equal? '(("- n" "Limit number of commits" "*-n256") ("- o" "Order commits by" "--[topo|author-date|date]-order") ("- g" "Show graph" "--graph")
                  ("- c" "Show graph in color" "--color") ("- d" "Show refnames" "*--decorate"))
                (group "Arguments"))
  (git-status-test:press! "- g g")
  (check (pair? (git-log-test:graph-rows))))

(test "L L then L x in the status buffer shows each listed commit's shortstat"
  (git-status-test:press! "L L")
  (check (pair? (margins)))
  (git-status-test:press! "x C-g")
  (test-runner:wait-until (lambda () (member '("1") (margin-texts))))
  (git-status-test:press! "L x L C-g"))

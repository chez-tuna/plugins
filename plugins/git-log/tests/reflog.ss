(import (tuna) (test) (test-user) (test-runner) (commands) (options) (tables) (buffers) (views) (layout) (modes) (ui) (status-line) (git)
        (git-mode) (git-diff) (git-status) (git-log) (transient-test) (git-log-test) (git-status-test))

(define repo (git-log-test:repository! "repo" 3))

(define status-view (git-status-test:view))

(define (back-to-status!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(define (s r) (git-log-test:short "repo" r))

(define (segments) (map test-user:element-text (test-user:elements (test-user:screen) "status-line-segment")))

(define (messages-during keys) (map condition-message (test-runner:reports-during (lambda () (git-status-test:press! keys)))))

(define (face-texts face)
  (map test-user:element-text
       (filter (lambda (e) (equal? face (test-user:element-attribute e "data-face")))
               (test-user:elements-with (test-user:screen) "data-face"))))

(test "l r shows the current branch's reflog in *git-reflog: NAME*: hash, index, command and message"
  (git-status-test:press! "l r")
  (check-equal? "*git-reflog: repo*" (git-log-test:shown))
  (check-equal? '(git-log:reflog-mode git-log:mode git-mode:mode ui:section-mode modes:special)
                (modes:ancestry (modes:major-mode (views:buffer (git-status-test:view)))))
  (check-equal? (list (string-append (s "main") " 0  commit           long")
                      (string-append (s "main~1") " 1  commit           Second commit")
                      (string-append (s "main~2") " 2  initial          First commit"))
                (git-log-test:rows))
  (check (member "Reflog for main" (segments))))

(test "the command is drawn in its face from git-log:reflog-faces, a command none names in git-log.reflog-other"
  (check-equal? '("commit" "commit" "initial") (face-texts "git-log.reflog-commit")))

(test "l O asks Show reflog for, default the current branch; l H shows HEAD's"
  (back-to-status!)
  (git-log-test:take-asked!)
  (git-log-test:answer! "feature")
  (git-status-test:press! "l O")
  (check-equal? '("Show reflog for (default main): ") (git-log-test:take-asked!))
  (check-equal? (string-append (s "feature") " 0  commit           Rename f.txt to feature.txt") (car (git-log-test:rows)))
  (check (exists (lambda (r) (git-status-test:contains? r " 3  branch           Created from main")) (git-log-test:rows)))
  (back-to-status!)
  (git-status-test:press! "l H")
  (check (member "Reflog for HEAD" (segments)))
  (check-equal? (string-append (s "main") " 0  commit           long") (car (git-log-test:rows))))

(test "a reflog loads git-log:reflog-limit entries; + doubles them"
  (options:set! git-log:reflog-limit 1)
  (back-to-status!)
  (git-status-test:press! "l r")
  (check-equal? 1 (length (git-log-test:row-values)))
  (check (member "Type + to show more history" (git-log-test:rows)))
  (git-status-test:press! "+")
  (check-equal? 2 (length (git-log-test:row-values)))
  (options:unset! git-log:reflog-limit))

(test "C-c C-n is undefined in a reflog; L is the margin menu, and the log arguments menu says it cannot be used"
  (check-equal? '("C-c C-n is undefined") (messages-during "C-c C-n"))
  (git-status-test:press! "L")
  (check-equal? '(("Margin" ("L" "Toggle visibility") ("l" "Cycle style") ("d" "Toggle details"))) (transient-test:menu))
  (git-status-test:press! "C-g")
  (check-equal? '("Cannot change log arguments in reflog buffers")
                (map condition-message (test-runner:reports-during
                                         (lambda () (views:call-with-view (git-status-test:view) (lambda () (commands:run git-log:show-arguments-menu))))))))

(test "a reflog's margin shows the age only"
  (let ([settings (tables:ref git-mode:margins git-log:reflog-mode #f)])
    (check-equal? '(shown) (enum-set->list (git-mode:margin-settings-parts settings)))))

(import (tuna) (test) (test-user) (test-runner) (git-test repositories) (options) (tables) (modes) (commands) (layout-split) (buffers) (views) (layout) (editing) (ui) (git)
        (git-mode) (git-diff) (git-status) (git-log) (transient-test) (git-log-test) (git-status-test))

(define repo (git-log-test:repository! "repo" 300))

(define status-view (git-status-test:view))

(define (back-to-status!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(define (h r) (git-log-test:hash "repo" r))

(define (s r) (git-log-test:short "repo" r))

(define (log-of! revision)
  (back-to-status!)
  (git-log-test:answer! revision)
  (git-status-test:press! "l o"))

(define (count) (length (git-log-test:row-values)))

(define (at) (ui:section-value (ui:section-at (git-status-test:view))))

(define (messages-during keys) (map condition-message (test-runner:reports-during (lambda () (git-status-test:press! keys)))))

(define (arguments) (buffers:with-buffer (views:buffer (git-status-test:view)) (git-log:arguments)))

(test "+ doubles the limit; - halves it; = removes it, and sets -n256 again"
  (log-of! "long")
  (check-equal? 256 (count))
  (git-status-test:press! "+")
  (check-equal? 301 (count))
  (check (member "-n512" (arguments)))
  (git-status-test:press! "-")
  (check-equal? 256 (count))
  (git-status-test:press! "=")
  (check-equal? 301 (count))
  (check (not (exists (lambda (a) (git-status-test:contains? a "-n")) (arguments))))
  (git-status-test:press! "=")
  (check-equal? 256 (count))
  (check (member "Type + to show more history" (git-log-test:rows))))

(test "- never halves the limit below one"
  (back-to-status!)
  (git-status-test:press! "l - n")
  (git-log-test:answer! "1" "long")
  (git-status-test:press! "- n o")
  (git-status-test:press! "-")
  (check-equal? 1 (count))
  (check (member "-n1" (arguments))))

(test "+, - and = with no limit set -n256"
  (git-status-test:press! "=")
  (git-status-test:press! "+")
  (check (member "-n256" (arguments)))
  (git-status-test:press! "=")
  (git-status-test:press! "-")
  (check (member "-n256" (arguments))))

(test "0 keeps its meaning, the diff context"
  (check-equal? git-diff:default-context (tables:ref git-mode:keymap "0" #f)))

(test "C-c C-n moves to the first parent's row; with a count, to that parent; a parent not shown or missing says so"
  (log-of! "develop")
  (git-status-test:press! "C-c C-n")
  (check-equal? (h "develop~1") (at))
  (git-status-test:go-to-section! (cons 'commit (h "develop")))
  (git-status-test:press! "C-u 2 C-c C-n")
  (check-equal? (h "feature") (at))
  (git-status-test:go-to-section! (cons 'commit (h "develop")))
  (check-equal? (list (string-append "Parent " (s "develop") "^3 does not exist")) (messages-during "C-u 3 C-c C-n"))
  (git-status-test:go-to-section! (cons 'commit (h "main~2")))
  (check-equal? (list (string-append "Parent " (s "main~2") "^1 does not exist")) (messages-during "C-c C-n"))
  (back-to-status!)
  (git-status-test:press! "l - n")
  (git-log-test:answer! "1" "develop")
  (git-status-test:press! "- n o")
  (check-equal? (list (string-append "Parent " (s "develop~1") " not found.  Try typing + first")) (messages-during "C-c C-n")))

(test "C-c C-n off a commit row does nothing"
  (log-of! "develop")
  (git-status-test:press! "M->")
  (check-equal? '() (messages-during "C-c C-n")))

(test "j asks In log, jump to, default the current branch, and moves to its row; a revision not shown says so"
  (log-of! "develop")
  (git-log-test:take-asked!)
  (git-log-test:answer! "")
  (git-status-test:press! "j")
  (check-equal? '("In log, jump to (default main): ") (git-log-test:take-asked!))
  (check-equal? (h "main") (at))
  (git-log-test:answer! "feature")
  (git-status-test:press! "j")
  (check-equal? (h "feature") (at))
  (git-log-test:answer! "long")
  (check-equal? '("long isn't visible in the current log buffer") (messages-during "j")))

(test "j on a fixup! commit offers the commit whose subject starts with what it fixes, not one that only mentions it"
  (git-log-test:git! "repo" "commit" "-q" "--allow-empty" "-m" "Second commit (x)")
  (git-log-test:git! "repo" "commit" "-q" "--allow-empty" "-m" "Mentions Second commit (x)")
  (git-log-test:git! "repo" "commit" "-q" "--allow-empty" "-m" "fixup! Second commit (x)")
  (log-of! "main")
  (git-status-test:go-to-section! (cons 'commit (h "main")))
  (git-log-test:take-asked!)
  (git-log-test:answer! "")
  (git-status-test:press! "j")
  (check-equal? (list (string-append "In log, jump to (default " (s "main~2") "): ")) (git-log-test:take-asked!))
  (check-equal? (h "main~2") (at))
  (git-log-test:git! "repo" "reset" "-q" "--soft" "HEAD~3"))

(test "git-log:move-to-revision from another Git buffer shows the log buffer first"
  (log-of! "develop")
  (back-to-status!)
  (git-log-test:answer! "feature")
  (views:call-with-view status-view (lambda () (commands:run git-log:move-to-revision "feature")))
  (git-status-test:settle!)
  (check-equal? "*git-log: repo*" (git-log-test:shown))
  (check-equal? (h "feature") (at)))

(test "q quits the view; with M-- it quits the commit buffer's view, or says there is none"
  (log-of! "develop")
  (check-equal? '("No revision buffer in this frame") (messages-during "M-- q"))
  (git-status-test:press! "RET")
  (layout:select! (find (lambda (v) (equal? "*git-log: repo*" (buffers:name (views:buffer v)))) (layout:views)))
  (check (exists (lambda (v) (equal? "*git-revision: repo*" (buffers:name (views:buffer v)))) (layout:views)))
  (git-status-test:press! "M-- q")
  (check (not (exists (lambda (v) (equal? "*git-revision: repo*" (buffers:name (views:buffer v)))) (layout:views)))))

(test "C-u C-u q kills every Git buffer of the repository, as q does everywhere"
  (log-of! "develop")
  (git-status-test:press! "C-u C-u q")
  (check (not (exists (lambda (b) (modes:derived? (modes:major-mode b) git-mode:mode)) (buffers:all))))
  (git-status:show repo)
  (git-status-test:settle!))

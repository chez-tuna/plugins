(import (tuna) (test) (test-user) (test-runner) (git-test repositories) (options) (hooks) (buffers) (document) (views) (layout) (editing) (ui) (git) (git-mode)
        (git-diff) (git-status) (git-log) (commit-graph) (transient-test) (git-log-test) (git-status-test))

(define repo (git-log-test:repository! "repo" 3))

(define git! git-log-test:git!)

(define status-view (git-status-test:view))

(define (back-to-status!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(define (h r) (git-log-test:hash "repo" r))

(define (s r) (git-log-test:short "repo" r))

(define (log-of! revision . keys)
  (back-to-status!)
  (git-log-test:answer! revision)
  (git-status-test:press! (string-append "l " (fold-left (lambda (acc k) (string-append acc k " ")) "" keys) "o")))

(define (face-texts face)
  (map test-user:element-text
       (filter (lambda (e) (equal? face (test-user:element-attribute e "data-face")))
               (test-user:elements-with (test-user:screen) "data-face"))))

(define (field row key) (cdr (assq key row)))

(test "a row is the abbreviated hash, the graph, the ref labels in Magit's order, then the summary"
  (log-of! "develop")
  (check-equal? (list (string-append (s "develop") " develop Merge branch 'feature' into develop")
                      (string-append (s "feature") " feature Rename f.txt to feature.txt")
                      (string-append (s "feature~1") " origin/feature Feature two"))
                (list-head (git-log-test:rows) 3))
  (check (member (s "develop") (face-texts "git-status.hash"))))

(test "each row is a commit section whose value is the full hash; RET shows its commit buffer"
  (check-equal? (list (h "develop") (h "feature")) (list-head (git-log-test:row-values) 2))
  (git-status-test:press! "C-n")
  (git-status-test:press! "RET")
  (check-equal? "*git-revision: repo*" (git-log-test:shown))
  (check (git-status-test:contains? (car (git-log-test:rows)) (h "feature"))))

(test "the graph: one row node per commit, the merge's lines as git draws them, a merge drawn as such, every row one width"
  (log-of! "develop")
  (let ([rows (map car (git-log-test:graph-rows))])
    (check-equal? '(0 1 1 1 0 0 0 0) (map (lambda (r) (field r 'column)) rows))
    (check-equal? '((1 0)) (map (lambda (p) (list (field p 'from) (field p 'to))) (field (list-ref rows 4) 'passing)))
    (check (field (car rows) 'merge?))
    (check (for-all (lambda (r) (= 2 (field r 'width))) rows))))

(test "without --color every lane is drawn in the plain colour; without --graph there is none"
  (log-of! "develop" "- c")
  (check (for-all cadr (git-log-test:graph-rows)))
  (log-of! "develop" "- g")
  (check-equal? '() (git-log-test:graph-rows)))

(test "a parent past a log cut at its limit keeps its lane to the last row; in a filtered log it is left out"
  (log-of! "develop" "- n")
  (git-log-test:answer! "3")
  (log-of! "develop" "- n" "- n")
  (let ([last (car (car (reverse (git-log-test:graph-rows))))])
    (check-equal? 2 (length (field last 'below))))
  (git-log-test:answer! "Feature")
  (log-of! "develop" "- F")
  (check-equal? '() (field (car (car (reverse (git-log-test:graph-rows)))) 'below)))

(test "in a range cut at its limit, a parent past the limit keeps its lane, and one the range leaves out gets none"
  (log-of! "develop" "- n")
  (git-log-test:answer! "2")
  (log-of! "feature~1..develop" "- n" "- n")
  (check-equal? (list (h "develop~1")) (map (lambda (b) (field b 'target)) (field (car (car (reverse (git-log-test:graph-rows)))) 'below))))

(test "a log refresh with the uncommitted row reads the status once and HEAD with it"
  ;; Only the refresh's own calls count: the refresh of the repository's
  ;; buffers that git-mode starts once its commands end may run meanwhile
  ;; in a task of its own.
  (let* ([counts (make-eq-hashtable)] [me (current-task)]
         [counter (lambda (name)
                    (lambda (next . arguments)
                      (when (eq? (current-task) me) (hashtable-update! counts name (lambda (n) (+ n 1)) 0))
                      (apply next arguments)))]
         [status (counter 'status)] [resolve (counter 'resolve)])
    (back-to-status!)
    (git-status-test:press! "l l")
    (advice-add! git:status status)
    (advice-add! git:resolve-commit resolve)
    (git-mode:refresh-buffer (views:buffer (git-status-test:view)))
    (advice-remove! git:status status)
    (advice-remove! git:resolve-commit resolve)
    (check-equal? '(1 0) (list (hashtable-ref counts 'status 0) (hashtable-ref counts 'resolve 0)))))

(test "with files, a rewritten parent that is no real parent is an indirect edge, drawn dashed"
  (git! "repo" "branch" "x" "main")
  (for-each (lambda (file message)
              (git-test/repositories:write-file! (string-append "repo/" file) (string-append message "\n"))
              (git! "repo" "add" file)
              (git! "repo" "commit" "-q" "-m" message "--" file))
            '("x.txt" "y.txt" "x.txt") '("x one" "y one" "x two"))
  (git! "repo" "update-ref" "refs/heads/x" "HEAD")
  (git! "repo" "reset" "-q" "--soft" "HEAD~3")
  (git! "repo" "reset" "-q" "x.txt" "y.txt")
  (back-to-status!)
  (git-log-test:answer! "x.txt")
  (git-status-test:press! "l - -")
  (git-log-test:answer! "x")
  (git-status-test:press! "o")
  (check-equal? (list (h "x") (h "x~2")) (git-log-test:row-values))
  (check-equal? '(indirect) (map (lambda (o) (field o 'kind)) (field (car (car (git-log-test:graph-rows))) 'out)))
  (git! "repo" "branch" "-q" "-D" "x"))

(test "squash!, fixup! and amend! at a summary's start, and each [text], are drawn in their faces"
  (git! "repo" "commit" "-q" "--allow-empty" "-m" "fixup! [wip] Second commit")
  (log-of! "main")
  (check-equal? '("fixup!") (face-texts "git-log.keyword-squash"))
  (check-equal? '("[wip]") (face-texts "git-log.keyword"))
  (git! "repo" "reset" "-q" "--soft" "HEAD~1"))

(test "with git-log:refs-after-summary? the labels follow the summary"
  (options:set! git-log:refs-after-summary? #t)
  (log-of! "feature")
  (check-equal? (string-append (s "feature") " Rename f.txt to feature.txt feature") (car (git-log-test:rows)))
  (options:unset! git-log:refs-after-summary?))

(test "-h shows each commit's headers in git-log:header-format, -s its diffstat, -p its diff, beside the lanes"
  (log-of! "feature" "- h")
  (check (member "Author:    Tuna <tuna@example.org>" (git-log-test:rows)))
  (log-of! "feature" "- h" "- s")
  (check (exists (lambda (l) (git-status-test:contains? l "1 file changed")) (git-log-test:rows)))
  (log-of! "feature" "- s" "- p")
  (check (member "renamed    f.txt -> feature.txt" (git-log-test:rows)))
  (check (pair? (test-user:elements (test-user:screen) "commit-graph-through"))))

(test "the files and hunks of a -p log's diff are committed changes, as a commit buffer's are, for s, u, k, a and v"
  (let* ([v (git-status-test:view)] [b (views:buffer v)]
         [file (find (lambda (s) (eq? (ui:section-type s) 'file)) (apply append (map ui:section-children (ui:top-sections b))))])
    (check-equal? 'committed (git-mode:section-side file v))))

(test "a log that stops at its -n ends with Type + to show more history, which runs +"
  (log-of! "main" "- n")
  (git-log-test:answer! "2")
  (log-of! "main" "- n" "- n")
  (check (member "Type + to show more history" (git-log-test:rows)))
  (test-user:click-element! (find (lambda (e) (equal? "Type + to show more history" (test-user:element-text e)))
                                  (test-user:elements (test-user:screen) "ui-link")))
  (git-status-test:settle!)
  (check-equal? 3 (length (git-log-test:row-values))))

(test "with git-log:auto-more?, n onto the link doubles the limit and point goes to the first new row; C-n does not"
  (options:set! git-log:auto-more? #t)
  (log-of! "long" "- n")
  (git-log-test:answer! "2")
  (log-of! "long" "- n" "- n")
  (git-status-test:go-to-section! (cons 'commit (h "long~1")))
  (git-status-test:press! "C-n")
  (check-equal? 2 (length (git-log-test:row-values)))
  (git-status-test:go-to-section! (cons 'commit (h "long~1")))
  (git-status-test:press! "n")
  (test-runner:wait-until (lambda () (= 4 (length (git-log-test:row-values)))))
  (git-status-test:settle!)
  (check-equal? (h "long~2") (ui:section-value (ui:section-at (git-status-test:view))))
  (options:unset! git-log:auto-more?))

(test "a log of the current branch starts with Uncommitted changes (N), joined to HEAD's row; RET and d d show the working tree's diff"
  (back-to-status!)
  (git-status-test:press! "l l")
  (check-equal? "Uncommitted changes (7)" (car (git-log-test:rows)))
  (let ([first (car (car (git-log-test:graph-rows)))])
    (check-equal? '(uncommitted 0) (list (field first 'mark) (field (car (field first 'out)) 'to))))
  (views:set-point! (git-status-test:view) 0)
  (git-status-test:press! "RET")
  (check (member "Changes from HEAD to working tree" (map test-user:element-text (test-user:elements (test-user:screen) "status-line-segment")))))

(test "a log of other revisions, or with git-log:show-uncommitted? off, has no such row"
  (log-of! "main")
  (check (not (equal? "Uncommitted changes (7)" (car (git-log-test:rows)))))
  (options:set! git-log:show-uncommitted? #f)
  (back-to-status!)
  (git-status-test:press! "l l")
  (check (not (equal? "Uncommitted changes (7)" (car (git-log-test:rows)))))
  (options:unset! git-log:show-uncommitted?))

(test "git-log:commit-rows never adds the uncommitted row"
  (back-to-status!)
  (let ([rows (git-log:commit-rows repo '("HEAD") '("--graph" "-n3") '())])
    (check-equal? 3 (length rows))
    (check (for-all (lambda (d) (eq? 'commit (cdr (assq 'type (cadr d))))) rows))))

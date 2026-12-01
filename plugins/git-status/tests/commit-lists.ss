(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (ui) (git) (git-mode) (git-log) (git-status)
        (git-status-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define (logs-during thunk)
  (let* ([seen '()] [note (lambda (next repository revisions arguments files) (set! seen (cons (list revisions arguments) seen)) (next repository revisions arguments files))])
    (advice-add! git:log note)
    (thunk)
    (advice-remove! git:log note)
    (reverse seen)))

(define (recent-log seen) (find (lambda (s) (member "-n10" (cadr s))) seen))

(define (young!)
  (git! "" "init" "-q" "-b" "main" "young")
  (git! "young" "config" "user.name" "Tuna")
  (git! "young" "config" "user.email" "tuna@example.org")
  (for-each (lambda (m) (git! "young" "commit" "-q" "--allow-empty" "-m" m)) '("one" "two" "three"))
  (git:find-repository (git-status-test:path "young")))

(define young (young!))

(git-status:show young)
(git-status-test:settle!)

(test "Recent commits in a repository of fewer commits than git-status:commit-count lists them all, with -n of that count and no range"
  (let ([seen (logs-during (lambda () (git-mode:refresh-repository young) (git-status-test:settle!)))])
    (check-equal? '(() ("--use-mailmap" "-n10" "--decorate=full")) (recent-log seen)))
  (ui:show-section! (git-status-test:view) (git-status-test:section '(recent . #f)))
  (check-equal? '("Recent commits" "main three" "two" "one")
                (map (lambda (l) (if (string=? l "Recent commits") l (substring l 8 (string-length l))))
                     (list-head (member "Recent commits" (git-status-test:status)) 4))))

(test "with the graph on, Recent commits still lists them all where HEAD~10 does not exist"
  (git-status-test:press! "L - g g")
  (let ([seen (logs-during (lambda () (git-mode:refresh-repository young) (git-status-test:settle!)))])
    (check-equal? '() (car (recent-log seen))))
  (check (member "Recent commits" (git-status-test:status))))

(test "with the graph on and HEAD~10 there, the range HEAD~10..HEAD goes with -n10"
  (for-each (lambda (i) (git! "young" "commit" "-q" "--allow-empty" "-m" (format "more ~a" i))) (iota 10))
  (let ([seen (logs-during (lambda () (git-mode:refresh-repository young) (git-status-test:settle!)))])
    (check-equal? '("HEAD~10..HEAD") (car (recent-log seen))))
  (git-status-test:press! "L - g g"))

(test "the other lists are logs of their ranges with the buffer's git-log:section-arguments"
  (let* ([repo (git-status-test:fresh! "repo")]
         [seen (logs-during (lambda () (git-mode:refresh-repository repo) (git-status-test:settle!)))])
    (check (member '(("origin/main..") ("--use-mailmap" "-n256" "--decorate=full")) seen))
    (check (member '(("..origin/main") ("--use-mailmap" "-n256" "--decorate=full")) seen))))

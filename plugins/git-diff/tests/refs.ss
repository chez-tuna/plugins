(import (tuna) (test) (test-user) (buffers) (document) (views) (layout) (layout-split) (ui) (git) (git-mode) (git-status) (git-diff)
        (git-status-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define repo (git-status-test:fresh! "repo"))

(git! "repo" "tag" "-a" "-m" "Version 1.0\n\nThe first release." "v1.0" "HEAD~1")
(git-mode:refresh-repository repo)
(git-status-test:settle!)

(define status-view (git-status-test:view))

(define (back-to-status!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(define (revision-lines) (git-status-test:status))

;; The buffer's text, blank lines too, which the lines drawn leave out.
(define (text-lines)
  (let* ([doc (buffers:document (views:buffer (git-status-test:view)))] [text (document:text doc 0 (document:length doc))])
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(= i (string-length text)) (reverse (cons (substring text start i) acc))]
        [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) acc))]
        [else (loop (+ i 1) start acc)]))))

(define (ends-with? s suffix)
  (and (>= (string-length s) (string-length suffix)) (string=? suffix (substring s (- (string-length s) (string-length suffix)) (string-length s)))))

(define (head-of name) (substring (git-status-test:git-out "repo" "rev-parse" name) 0 40))

(test "RET on the Head: line shows the branch's commit buffer, selected"
  (git-status-test:go-to! "Head:")
  (git-status-test:press! "RET")
  (check-equal? "*git-revision: repo*" (git-status-test:shown-buffer))
  (check (ends-with? (car (revision-lines)) (head-of "main"))))

(test "RET on an annotated tag's line shows its commit buffer, headed by the tag"
  (back-to-status!)
  (git-status-test:go-to! "Tag:")
  (git-status-test:press! "RET")
  (check-equal? "Tagger: Tuna <tuna@example.org>" (car (revision-lines)))
  (git! "repo" "tag" "v1.1"))

(test "a commit buffer of an annotated tag starts with Tagger:, a blank line, the tag's message and a blank line"
  (layout:select! (layout:display-buffer (git-diff:show-revision repo "v1.0" '())))
  (git-status-test:settle!)
  (check-equal? '("Tagger: Tuna <tuna@example.org>" "" "Version 1.0" "" "The first release." "")
                (list-head (text-lines) 6))
  (let ([s (ui:section-at (git-status-test:view))])
    (check-equal? '(tag "v1.0") (list (ui:section-type s) (ui:section-value s))))
  (layout:select! (layout:display-buffer (git-diff:show-revision repo "v1.1" '())))
  (git-status-test:settle!)
  (check (not (equal? "Tagger: " (substring (car (revision-lines)) 0 8)))))

(test "d d on the Head: line, with an upstream, diffs the upstream against the branch"
  (back-to-status!)
  (git-status-test:go-to! "Head:")
  (git-status-test:press! "d d")
  (check-equal? "Changes in origin/main...main" (git-diff:description (git-diff:buffer-spec (views:buffer (git-status-test:view))))))

(test "d d on the Head: line with no upstream: the working tree against the branch when anything is modified, else its commit"
  (back-to-status!)
  (git! "repo" "branch" "--unset-upstream" "main")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Head:")
  (git-status-test:press! "d d")
  (check-equal? "Changes from main to working tree" (git-diff:description (git-diff:buffer-spec (views:buffer (git-status-test:view)))))
  (back-to-status!)
  (git! "repo" "stash" "-q" "-u")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Head:")
  (git-status-test:press! "d d")
  (check-equal? "*git-revision: repo*" (git-status-test:shown-buffer))
  (git! "repo" "stash" "pop" "-q"))

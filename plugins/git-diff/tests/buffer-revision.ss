(import (tuna) (test) (buffers) (layout) (git) (git-diff) (git-status) (git-status-test))

(define repo (git-status-test:fresh! "repo"))

(define (rev-of name) (let ([out (git-status-test:git-out "repo" "rev-parse" name)]) (substring out 0 (- (string-length out) 1))))

(test "git-diff:buffer-revision gives a commit buffer's commit, whole, and #f for a diff buffer or another buffer"
  (let ([commit (git-diff:show-revision repo "HEAD~1" '())])
    (check-equal? (rev-of "HEAD~1") (git-diff:buffer-revision commit)))
  (let ([diff (git-diff:show repo (git-diff:unstaged-spec) '())])
    (check-equal? #f (git-diff:buffer-revision diff)))
  (check-equal? #f (git-diff:buffer-revision (git-status-test:status-buffer)))
  (check-raises assertion-violation? (git-diff:buffer-revision "HEAD")))

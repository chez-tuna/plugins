(import (tuna) (test) (buffers) (layout) (tables) (modes) (git-diff) (git-status-test))

(define repo (git-status-test:fresh! "repo"))

(define status-view (git-status-test:view))

(define (press! keys) (git-status-test:press! keys))

(define (back-to-status!)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(define asked '())

(define (diff-buffer? b) (modes:derived? (modes:major-mode b) git-diff:mode))

(define (noting b)
  (set! asked (cons (buffers:name b) asked))
  #f)

(define (take-asked!) (let ([a (reverse asked)]) (set! asked '()) a))

(tables:set! layout:display-rules diff-buffer? noting)

(test "d u where the diff buffer is already shown asks the display rules again"
  (press! "d u")
  (back-to-status!)
  (take-asked!)
  (press! "d u")
  (check-equal? '("*git-diff: repo*") (take-asked!)))

(test "RET on a commit row where the commit buffer is already shown asks the display rules again"
  (back-to-status!)
  (git-status-test:go-to-in! "Second commit" '(unpushed . "@{upstream}"))
  (press! "RET")
  (back-to-status!)
  (take-asked!)
  (press! "RET")
  (check-equal? '("*git-revision: repo*") (take-asked!)))

(test "d c on a commit row where the commit buffer is already shown asks the display rules again"
  (back-to-status!)
  (take-asked!)
  (press! "d c")
  (check-equal? '("*git-revision: repo*") (take-asked!)))

(test "d d in a commit buffer asks the display rules again"
  (press! "d d")
  (check-equal? '("*git-revision: repo*") (take-asked!)))

#!tuna
(import (tuna) (completion) (commands) (hooks) (layout) (views) (minibuffer) (test-user) (test-runner))

(define (session) (views:call-with-view (layout:selected-view) completion:current-session))

(define (choices)
  (let ([s (session)])
    (test-runner:wait-until (lambda () (not (completion:session-busy? s))))
    (let ([ms (completion:session-matches s)])
      (map (lambda (k) (completion:text s (completion:matches-ref ms k))) (iota (completion:matches-count ms))))))

(define (selected)
  (let* ([s (session)] [m (completion:selected s)])
    (and m (completion:text s m))))

(define %ended '())

;; A command may pause past test-user:settle, as when it visits a file,
;; so a test that needs it done waits for its end.
(define (press-until-ended! keys command)
  (set! %ended '())
  (test-user:press! keys)
  (test-runner:wait-until (lambda () (memq command %ended))))

;; A quit reports nothing, so this checks that C-g ended the prompt it
;; quits, by identity, since a nested read leaves the outer prompt.
(define (quit!)
  (let* ([p (minibuffer:current-prompt)]
         [reported (test-runner:reports-during (lambda () (test-user:press! "C-g")))])
    (unless (and p (not (eq? p (minibuffer:current-prompt))))
      (assertion-violation 'completion-test/picking:quit! "C-g left the prompt waiting" p))
    reported))

(hooks:add! commands:after-command (lambda (command) (set! %ended (cons command %ended))))

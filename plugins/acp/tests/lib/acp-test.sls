#!tuna
(import (tuna) (acp) (jsonrpc) (processes) (hooks) (tables) (acp-test fake) (test-runner))

(define (use-fake! . environment)
  (tables:set! acp:agents 'fake
    (acp:agent "Fake" (acp-test/fake:command) [environment environment])))

(define (describe item)
  (cond
    [(acp:user-message? item) (list 'user (acp:user-message-text item))]
    [(acp:reply? item) (list 'reply (acp:reply-text item))]
    [(acp:thought? item) (list 'thought (acp:thought-text item))]
    [(acp:tool-call? item) (list 'tool (acp:tool-call-id item) (acp:tool-call-status item))]
    [(acp:notice? item) (list 'notice (acp:notice-level item) (acp:notice-text item))]
    [else item]))

(define (transcript s) (map describe (acp:session-transcript s)))

(define (activity-is? s activity) (lambda () (eq? (acp:session-activity s) activity)))

(define (idle s) (test-runner:wait-until (activity-is? s 'idle)))

(define (started directory)
  (let ([s (acp:start 'fake directory)])
    (idle s)
    s))

;; What is told to the agent and waits for its answer pauses the task that
;; tells it, so a test tells it in a task of its own when it must act
;; meanwhile. A refusal is the task's value, as a task that ends by a
;; raise is reported.
(define (in-task thunk)
  (spawn-task
    (lambda (restore)
      (guard (c [(acp:refused? c) (list 'refused (condition-message c))])
        (thunk)))))

(define (outcome t) (test-runner:join t))

(define (turn! s text)
  (acp:send! s text)
  (test-runner:wait-until (lambda () (not (eq? (acp:session-activity s) 'idle))))
  (idle s))

(define (permission s tool-id)
  (test-runner:wait-until
    (lambda () (find (lambda (p) (equal? tool-id (acp:tool-call-id (acp:permission-tool-call p)))) (acp:session-permissions s))))
  (find (lambda (p) (equal? tool-id (acp:tool-call-id (acp:permission-tool-call p)))) (acp:session-permissions s)))

(define (option-of p kind)
  (find (lambda (o) (eq? (acp:permission-option-kind o) kind)) (acp:permission-options p)))

(define (agent-pid s) (processes:pid (jsonrpc:connection-process (acp:session-connection s))))

(define (child-pids s)
  (map cdr (filter (lambda (child) (equal? (car child) (acp:session-id s))) (acp-test/fake:children (agent-pid s)))))

#!tuna
(import (options) (hooks) (commands) (ask) (buffers) (document) (files) (views) (layout) (conflicts) (test-user) (test-runner))

;; The files a test's check calls conflicted, by path, and how often the
;; check ran for each, so a test can wait for a check that finds nothing.
(define %conflicted (make-hashtable string-hash string=?))

(define %checks (make-hashtable string-hash string=?))

(define (%check b)
  (let ([path (files:path b)])
    (hashtable-update! %checks path (lambda (n) (+ n 1)) 0)
    (hashtable-ref %conflicted path #f)))

(define (path name) (string-append (getenv "HOME") "/" name))

(define (set-conflicted! name conflicted?) (hashtable-set! %conflicted (path name) conflicted?))

(define (checks name) (hashtable-ref %checks (path name) 0))

(define (write-file! name text) (call-with-output-file (path name) (lambda (p) (put-string p text)) 'replace))

(define (read-file name) (call-with-input-file (path name) get-string-all))

(define (text b) (document:text (buffers:document b)))

(define (on? b) (buffers:with-buffer b (conflicts:mode)))

;; The check runs in a task after the visit, so this waits for it.
(define (visit! name text conflicted?)
  (write-file! name text)
  (set-conflicted! name conflicted?)
  (let* ([before (checks name)] [b (files:visit (path name))])
    (layout:switch-to-buffer b)
    (test-runner:wait-until (lambda () (> (checks name) before)))
    (test-user:settle)
    b))

(define (revert! b name text conflicted?)
  (write-file! name text)
  (set-conflicted! name conflicted?)
  (let ([before (checks name)])
    (files:revert-from-file b)
    (test-runner:wait-until (lambda () (> (checks name) before)))
    (test-user:settle)))

(define (point) (views:point (layout:selected-view)))

(define (line-of b p) (document:line (buffers:document b) p))

(define (point-line b) (line-of b (point)))

(define (go-to-line! b line)
  (views:set-point! (layout:selected-view) (document:line-start (buffers:document b) line))
  (test-user:settle))

(define %said '())

(define (take-said!) (let ([s (reverse %said)]) (set! %said '()) s))

(define (messages-during keys)
  (map condition-message (test-runner:reports-during (lambda () (test-user:press! keys)))))

(define %resolved '())

(define (take-resolved!)
  (test-user:settle)
  (let ([r (reverse %resolved)]) (set! %resolved '()) r))

;; A save's resolved entries run in a task of their own.
(define (wait-resolved! name)
  (test-runner:wait-until (lambda () (member name %resolved)))
  (take-resolved!))

(define (run! command)
  (views:call-with-view (layout:selected-view) (lambda () (commands:run command)))
  (test-user:settle))

(hooks:add! conflicts:file-checks %check)
(hooks:add! conflicts:resolved (lambda (b) (set! %resolved (cons (buffers:name b) %resolved))))
(options:set! ask:message-writer (lambda (text) (set! %said (cons text %said))))

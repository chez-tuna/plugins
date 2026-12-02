#!tuna
(import (buffers) (document) (files) (layout) (views) (git) (git-mode) (diff-gutter) (test-user) (test-runner)
        (git-status-test) (git-test repositories))

;; The history of git-test/repositories:file-history!, its lib.py
;; visited in the selected view, point on its first line.
(define (repository! name)
  (git-test/repositories:file-history! name)
  (let ([repository (git:find-repository (git-test/repositories:path name))])
    (git-test/repositories:git! name "config" "user.name" "Tuna")
    (git-test/repositories:git! name "config" "user.email" "tuna@example.org")
    repository))

(define (visit! name file)
  (let ([b (files:visit (git-test/repositories:path (string-append name "/" file)))])
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) 1)
    (diff-gutter:current-hunks b)
    (test-user:settle)
    b))

(define (view) (layout:selected-view))

(define (shown) (buffers:name (views:buffer (view))))

(define (text) (document:text (buffers:document (views:buffer (view)))))

(define (point-line) (document:line (buffers:document (views:buffer (view))) (views:point (view))))

(define (go-to-line! line)
  (views:set-point! (view) (max 1 (document:line-start (buffers:document (views:buffer (view))) line))))

(define (short name revision)
  (let ([s (git-status-test:git-out name "rev-parse" "--short" revision)]) (substring s 0 (- (string-length s) 1))))

(define (press! keys) (git-status-test:press! keys))

;; The menu shows once its command has found the repository, which runs
;; git, so its key is pressed after.
(define (menu! key)
  (git-status-test:press! "C-c M-g")
  (git-status-test:press! key))

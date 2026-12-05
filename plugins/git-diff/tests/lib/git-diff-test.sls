#!tuna
(import (buffers) (layout) (git-status-test))

(define (press! keys) (git-status-test:press! keys))

(define (back-to-status! status-view)
  (layout:select! status-view)
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!))

(define (diff-buffer) (buffers:find "*git-diff: repo*"))

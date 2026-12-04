#!tuna
;; files-test keeps the messages, which ask's own writer would report as
;; warnings.
(import (test-runner) (document) (buffers) (views) (layout) (modes) (files-test) (file-watch) (file-watch-test))

(define (text b) (document:text (buffers:document b)))

(define (wait-for-text b expected) (test-runner:wait-until (lambda () (equal? expected (text b)))))

(define (show! b)
  (let ([v (layout:selected-view)])
    (views:set-buffer! v b)
    v))

(define (lighters v) (map modes:lighter (filter modes:lighter (modes:active-minor-modes v))))

;; The watches file-watch hands out, kept from its own calls, so a count
;; needs no system's table of watches.
(define %watches '())

;; The folders the active watches need the system to watch: one for a
;; watched folder, and one for all the watched files in a folder.
(define (watched-folders)
  (let loop ([ws (filter file-watch:active? %watches)] [folders '()])
    (if (null? ws)
        (length folders)
        (let* ([path (file-watch:path (car ws))]
               [folder (if (file-directory? path) path (path-parent path))])
          (loop (cdr ws) (if (member folder folders) folders (cons folder folders)))))))

(advice-add! file-watch:watch!
  (lambda (next path handler)
    (let ([w (next path handler)])
      (set! %watches (cons w %watches))
      w)))

(advice-add! file-watch:unwatch!
  (lambda (next w)
    (set! %watches (remq w %watches))
    (next w)))

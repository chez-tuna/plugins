#!tuna
(import (options) (ask) (buffers) (document) (views) (layout) (ui) (git) (git-mode) (git-log) (commit-graph) (git-status-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define (out name . arguments) (apply git-status-test:git-out name arguments))

(define (trimmed s) (substring s 0 (fx- (string-length s) 1)))

(define (hash name revision) (trimmed (out name "rev-parse" revision)))

(define (short name revision) (trimmed (out name "rev-parse" "--short" revision)))

;; The status buffer's sample, with feature, develop and long, the
;; working tree changed.
(define (repository! name long)
  (let ([repo (git-status-test:fresh! name)])
    (git-test/repositories:history! name long)
    (git! name "remote" "set-head" "origin" "main")
    (git-mode:refresh-repository repo)
    (git-status-test:settle!)
    repo))

(define (view) (git-status-test:view))

(define (shown) (git-status-test:shown-buffer))

(define (rows) (git-status-test:status))

;; The commit rows' hashes, top to bottom, as git's short names.
(define (row-values)
  (map ui:section-value (filter (lambda (s) (eq? (ui:section-type s) 'commit)) (ui:top-sections (views:buffer (view))))))

;; Each drawn graph row's datum, top to bottom.
(define (graph-rows)
  (let* ([doc (buffers:document (views:buffer (view)))] [n (document:length doc)])
    (let loop ([p 0] [acc '()])
      (if (= p n)
          (reverse acc)
          (let ([t (document:token doc p)])
            (loop (+ p 1)
                  (if (and (document:node? t) (document:atom? t) (document:node-attribute t 'row #f) (= (document:node-start t) p))
                      (cons (list (document:node-attribute t 'row) (document:node-attribute t 'plain)) acc)
                      acc)))))))

(define %answers '())

(define %asked '())

(define (answer! . answers) (set! %answers (append %answers answers)))

(define (take-asked!) (let ([s (reverse %asked)]) (set! %asked '()) s))

(define (%next question)
  (set! %asked (cons question %asked))
  (when (null? %answers)
    (error 'git-log-test "no answer" question))
  (let ([a (car %answers)]) (set! %answers (cdr %answers)) a))

(options:set! ask:line-with-candidates-reader (lambda (question candidates default) (%next question)))
(options:set! ask:line-reader (case-lambda [(q) (%next q)] [(q d) (%next q)]))
(options:set! ask:number-reader (lambda (q) (string->number (%next q))))

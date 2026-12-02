#!tuna
(import (keys) (buffers) (document) (views) (layout) (files) (kill-ring) (git) (git-links) (test-user) (git-status-test)
        (git-test repositories))

(define git! git-test/repositories:git!)

(define (path name) (git-test/repositories:path name))

(define (numbered from to)
  (if (> from to) "" (string-append "line " (number->string from) "\n" (numbered (+ from 1) to))))

;; A repository whose origin is configured as a GitHub address that a
;; local url.insteadOf sends to a bare repository beside it, so the
;; forge address and the place git fetches from differ.
(define (repository! name)
  (let ([bare (string-append name "-origin.git")])
    (git! "" "init" "-q" "--bare" "-b" "main" bare)
    (git! "" "init" "-q" "-b" "main" name)
    (git! name "config" "user.name" "Tuna")
    (git! name "config" "user.email" "tuna@example.org")
    (git! name "config" (string-append "url." (path bare) ".insteadOf") "git@github.com:ada/proj.git")
    (git! name "remote" "add" "origin" "git@github.com:ada/proj.git")
    (git! name "remote" "add" "fork" "https://codeberg.org/bob/proj.git")
    (git-test/repositories:write-file! (string-append name "/src/a.txt") (numbered 1 12))
    (git-test/repositories:write-file! (string-append name "/README.md") "# Proj\n\nSee https://tuna.example/docs\n")
    (git! name "add" "-A")
    (git! name "commit" "-qm" "First")
    (git-test/repositories:write-file! (string-append name "/src/a.txt") (string-append (numbered 1 6) "SEVEN\n" (numbered 8 12)))
    (git! name "commit" "-qam" "Second\n\nDetails at https://tuna.example/issue/7")
    (git! name "push" "-q" "-u" "origin" "main")
    (git:find-repository (path name))))

(define (commit-of name revision)
  (let ([out (git-status-test:git-out name "rev-parse" revision)]) (substring out 0 (- (string-length out) 1))))

(define (visit! file line)
  (let ([b (files:visit (path file))])
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) (document:line-start (buffers:document b) line))
    b))

(define (line-start line) (document:line-start (buffers:document (views:buffer (layout:selected-view))) line))

(define (select! start end)
  (let ([v (layout:selected-view)])
    (views:set-point! v end)
    (views:set-mark! v start)))

(define (copied) (kill-ring:text (kill-ring:current)))

(define (browsed)
  (map cdr (filter (lambda (call) (equal? "browse-url" (car call))) (test-user:take-page-calls!))))

(keys:bind! keys:global "C-c g c" git-links:copy-file)
(keys:bind! keys:global "C-c g o" git-links:browse-file)
(keys:bind! keys:global "C-c g r" git-links:copy-repository)
(keys:bind! keys:global "C-c g R" git-links:browse-repository)
(keys:bind! keys:global "C-c g k" git-links:copy-commit)
(keys:bind! keys:global "C-c g K" git-links:browse-commit)

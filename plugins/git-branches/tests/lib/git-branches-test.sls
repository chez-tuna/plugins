#!tuna
(import (options) (ask) (processes) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define (out name . arguments) (apply git-status-test:git-out name arguments))

(define (refs! name)
  (let ([repo (git-status-test:fresh! name)])
    (git! name "branch" "merged" "HEAD~2")
    (git! name "tag" "-a" "-m" "Version 1.0" "v1.0" "HEAD~2")
    (git! name "tag" "v1.1" "HEAD")
    (git! name "stash" "-q" "-u")
    (git! name "checkout" "-q" "-b" "topic" "HEAD~2")
    (git-test/repositories:write-file! (string-append name "/t.txt") "topic\n")
    (git! name "add" "t.txt")
    (git! name "commit" "-qm" "Topic commit")
    (git! name "push" "-q" "-u" "origin" "topic")
    (git! name "checkout" "-q" "main")
    (git! name "stash" "pop" "-q" "--index")
    (git! "" "clone" "-q" "--bare" (string-append "origin-" name ".git") (string-append "fork-" name ".git"))
    (git! name "remote" "add" "fork" (string-append "../fork-" name ".git"))
    (git! name "fetch" "-q" "fork")
    (git-test/repositories:write-file! (string-append name "/s.txt") "stashed\n")
    (git! name "add" "s.txt")
    (git! name "stash" "push" "-q" "-m" "Stashed work" "--" "s.txt")
    (git-mode:refresh-repository repo)
    (git-status-test:settle!)
    repo))

;; Every question is answered from one queue, in order, and noted.
(define %answers '())

(define %asked '())

(define (answer! . answers) (set! %answers (append %answers answers)))

(define (take-asked!) (let ([s (reverse %asked)]) (set! %asked '()) s))

(define (%next question)
  (set! %asked (cons question %asked))
  (when (null? %answers)
    (error 'git-branches-test "no answer" question))
  (let ([a (car %answers)]) (set! %answers (cdr %answers)) a))

(define (%lines s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length s)) (reverse (if (< start i) (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring s start i) acc))]
      [else (loop (+ i 1) start acc)])))

(define (branches name) (%lines (out name "for-each-ref" "--format=%(refname:short)" "refs/heads")))

(define (head name) (car (%lines (out name "rev-parse" "--abbrev-ref" "HEAD"))))

(define (config name key)
  (let-values ([(status output errors)
                (processes:run "git" (list "config" "--get" key) #f (processes:options [directory (git-test/repositories:path name)]))])
    (and (eqv? status 0) (car (%lines (utf8->string output))))))

(options:set! ask:choice-reader (lambda (question choices)
                                  (let ([a (%next question)])
                                    (if (string=? a "") (cdr (car choices)) (cdr (or (assoc a choices) (error 'git-branches-test "no such choice" a)))))))
(options:set! ask:line-with-candidates-reader (lambda (question candidates default) (%next question)))
(options:set! ask:line-reader (case-lambda [(q) (%next q)] [(q d) (%next q)]))
(options:set! ask:y-or-n-reader %next)
(options:set! ask:yes-or-no-reader %next)
(options:set! ask:multiple-choice-reader
  (lambda (question options)
    (let ([key (%next question)])
      (ask:option-value (or (find (lambda (o) (equal? key (ask:option-key o))) options) (error 'git-branches-test "no such key" key))))))

#!tuna
(import (options) (ask) (commands) (document) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-status-test) (git-test repositories))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (out . arguments) (utf8->string (apply git! arguments)))

(define (trimmed s) (if (and (> (string-length s) 0) (char=? (string-ref s (- (string-length s) 1)) #\newline)) (substring s 0 (- (string-length s) 1)) s))

(define (hash r) (trimmed (out "rev-parse" r)))

(define (short-hash r) (trimmed (out "rev-parse" "--short" r)))

(define (subject r) (trimmed (out "log" "-1" "--format=%s" r)))

(define (file name) (git-status-test:read-file (string-append "repo/" name)))

(define (repository!)
  (git-test/repositories:rewriting! "repo")
  (let ([repo (git:find-repository (git-status-test:path "repo"))])
    (git-status:show repo)
    (git-status-test:settle!)
    repo))

(define (refresh! repo)
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(define (show-commits!)
  (for-each (lambda (id) (let ([s (git-status-test:section id)]) (when s (ui:show-section! (git-status-test:view) s))))
            '((unpushed . "@{upstream}") (recent . #f))))

(define (go-to-commit! text)
  (show-commits!)
  (git-status-test:go-to! text))

(define (fails! . arguments)
  (git-test/repositories:run! "repo" "sh" "-c"
    (string-append "git" (apply string-append (map (lambda (a) (string-append " '" a "'")) arguments)) " >/dev/null 2>&1 || true")))

(define (reset-to! repo r)
  (git! "reset" "-q" "--hard" r)
  (git! "clean" "-qfd")
  (refresh! repo))

(define (write-and-stage!)
  (git-test/repositories:write-file! "repo/f.txt" "a\nB2\nc\nstaged\n")
  (git! "add" "f.txt")
  (git-test/repositories:write-file! "repo/f.txt" "a\nB2\nc\nstaged\nunstaged\n"))

(define (lines b)
  (let loop ([chars (string->list (document:text (buffers:document b)))] [line '()] [acc '()])
    (cond
      [(null? chars) (reverse (if (null? line) acc (cons (list->string (reverse line)) acc)))]
      [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) acc))]
      [else (loop (cdr chars) (cons (car chars) line) acc)])))

(define (point-line b) (document:line (buffers:document b) (views:point (layout:selected-view))))

(define (go-to-line! b line)
  (views:set-point! (layout:selected-view) (document:line-start (buffers:document b) line)))

(define (run! command)
  (views:call-with-view (git-status-test:view) (lambda () (commands:run command)))
  (git-status-test:settle!))

(define %choices '())

(define %chosen '())

(define (choose! . keys) (set! %choices (append %choices keys)))

(define (take-chosen!) (let ([c (reverse %chosen)]) (set! %chosen '()) c))

(options:set! ask:multiple-choice-reader
  (lambda (question options)
    (set! %chosen (cons question %chosen))
    (let ([key (car %choices)])
      (set! %choices (cdr %choices))
      (ask:option-value (find (lambda (o) (string=? key (ask:option-key o))) options)))))

(options:set! ask:choice-reader
  (lambda (question choices)
    (set! %chosen (cons question %chosen))
    (let ([key (car %choices)])
      (set! %choices (cdr %choices))
      (cdr (assoc key choices)))))

(options:set! ask:yes-or-no-reader
  (lambda (question)
    (set! %chosen (cons question %chosen))
    (let ([key (car %choices)])
      (set! %choices (cdr %choices))
      (string=? key "yes"))))

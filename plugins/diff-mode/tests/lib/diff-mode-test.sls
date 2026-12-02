#!tuna
(import (options) (hooks) (commands) (ask) (buffers) (document) (views) (layout) (files) (test-runner) (test-user)
        (eval-test caught-reports))

(define (path name) (string-append (getenv "HOME") "/" name))

(define (write! name text)
  (let loop ([folder (path-parent (path name))])
    (unless (file-exists? folder)
      (loop (path-parent folder))
      (mkdir folder)))
  (call-with-output-file (path name) (lambda (p) (put-string p text)) 'replace))

(define (read name) (call-with-input-file (path name) get-string-all))

(define (view) (layout:selected-view))

(define (buffer) (views:buffer (view)))

(define (text . b) (let ([b (if (null? b) (buffer) (car b))]) (document:text (buffers:document b) 0 (document:length (buffers:document b)))))

(define (visit! name)
  (let ([b (files:visit (path name))])
    (layout:switch-to-buffer b)
    (views:set-point! (view) 0)
    b))

(define (line-start line) (document:line-start (buffers:document (buffer)) line))

(define (go-to-line! line) (views:set-point! (view) (line-start line)))

(define (point-line) (document:line (buffers:document (buffer)) (views:point (view))))

(define (line-text)
  (let* ([s (text)] [start (document:offset (buffers:document (buffer)) (line-start (point-line)) (document:unit characters))])
    (let loop ([e start]) (if (or (= e (string-length s)) (char=? (string-ref s e) #\newline)) (substring s start e) (loop (+ e 1))))))

(define %said '())

(define %asked '())

(define %answers '())

(define (answer! . answers) (set! %answers (append %answers answers)))

(define (%next-answer question)
  (set! %asked (cons question %asked))
  (when (null? %answers) (error 'diff-mode-test "no answer" question))
  (let ([a (car %answers)]) (set! %answers (cdr %answers)) a))

(define (take-said!) (let ([s (reverse %said)]) (set! %said '()) s))

(define (take-asked!) (let ([s (reverse %asked)]) (set! %asked '()) s))

(define %commands 0)

(define (press! keys)
  (test-user:press! keys)
  (test-runner:wait-until (lambda () (= %commands 0)))
  (test-user:settle))

(define (reported keys)
  (map (lambda (c) (condition-message c)) (eval-test/caught-reports:during (lambda () (press! keys)))))

(hooks:add! commands:before-command (lambda (command) (set! %commands (+ %commands 1))))
(hooks:add! commands:after-command (lambda (command) (set! %commands (- %commands 1))))
(options:set! ask:message-writer (lambda (text) (set! %said (cons text %said))))
(options:set! ask:y-or-n-reader %next-answer)
(options:set! ask:yes-or-no-reader %next-answer)
(options:set! ask:file-name-reader (case-lambda [(q) (%next-answer q)] [(q f) (%next-answer q)]))

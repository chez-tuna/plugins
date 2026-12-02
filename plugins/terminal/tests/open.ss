(import (tuna) (test) (test-runner) (test-user) (options) (ask) (commands) (buffers) (processes) (views) (layout)
        (files) (terminal) (terminal-test))

(options:set! terminal:shell '("bash" "--norc" "--noprofile"))
(options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))

(define (shown) (views:buffer (layout:selected-view)))

(define (shown-name) (buffers:name (shown)))

(define (run! command prefix)
  (buffers:with-buffer (shown)
    (views:call-with-view (layout:selected-view)
      (lambda () (parameterize ([commands:prefix-argument prefix]) (commands:run command)))))
  (test-user:settle))

(define (open! prefix) (run! terminal:open prefix))

(define (open-in-project! prefix) (run! terminal:open-in-project prefix))

(define (show! b) (layout:switch-to-buffer b) (test-user:settle))

(define (path name) (string-append (getenv "HOME") "/" name))

(test "terminal:start names its buffer as asked, made free, or after its program"
  (let* ([t (terminal:start #f #f "*mine*")] [u (terminal:start #f #f "*mine*")] [v (terminal:start '("sleep" "30"))])
    (check-equal? '("*mine*" "*mine*<2>" "*sleep*") (map buffers:name (list t u v)))
    (for-each buffers:kill! (list t u v)))
  (check-raises (test-runner:raised-with 'terminal:start "not a string or #f") (terminal:start #f #f 'name)))

(test "terminal:open with no prefix starts *terminal* when no shell runs, in the current buffer's folder"
  (show! (buffers:make "notes" ""))
  (open! #f)
  (check-equal? "*terminal*" (shown-name))
  (check-equal? (files:directory (buffers:find "notes")) (terminal:directory (shown)))
  (terminal-test:wait-for (shown) "$ "))

(test "C-u terminal:open starts another shell; C-u N shows *terminal*<N>, started when there is none, and C-u 1 shows *terminal*"
  (open! '(4))
  (check-equal? "*terminal*<2>" (shown-name))
  (open! 1)
  (check-equal? "*terminal*" (shown-name))
  (open! 2)
  (check-equal? "*terminal*<2>" (shown-name))
  (open! 3)
  (check-equal? "*terminal*<3>" (shown-name))
  (check (terminal:terminal? (shown))))

(test "plain terminal:open shows the shell used last, not the base-named one"
  (show! (buffers:find "*terminal*<2>"))
  (show! (buffers:find "notes"))
  (open! #f)
  (check-equal? "*terminal*<2>" (shown-name)))

(test "a program's terminal is never the shell terminal:open finds"
  (let ([program (terminal:start '("sleep" "600"))])
    (show! program)
    (show! (buffers:find "notes"))
    (open! #f)
    (check-equal? "*terminal*<2>" (shown-name))
    (open! 4)
    (check-equal? "*terminal*<4>" (shown-name))
    (buffers:kill! program)))

(test "with terminal:kill-buffer-on-exit? off, an ended shell terminal:open finds gets a new shell in its buffer, below what it showed"
  (options:set! terminal:kill-buffer-on-exit? #f)
  (begin
    (let ([t (buffers:find "*terminal*<4>")])
      (terminal:send! t "echo before-exit; exit\r")
      (test-runner:wait-until (lambda () (processes:status (terminal:process t))))
      (show! t)
      (show! (buffers:find "notes"))
      (open! #f)
      (check (eq? t (shown)))
      (check (not (processes:status (terminal:process t))))
      (terminal-test:wait-for t "$ ")
      (terminal:send! t "echo after\r")
      (terminal-test:wait-for t "\nafter\n")
      (let ([text (terminal-test:text t)])
        (check (< (terminal-test:index-of text "before-exit") (terminal-test:index-of text "[The program")
                  (terminal-test:index-of text "after"))))))
  (options:unset! terminal:kill-buffer-on-exit?))

(define (project! name)
  (mkdir (path name))
  (mkdir (path (string-append name "/.hg")))
  (call-with-output-file (path (string-append name "/file.txt")) (lambda (p) (put-string p "text\n")))
  (files:visit (path (string-append name "/file.txt"))))

(define alpha (project! "alpha"))
(define beta (project! "beta"))

(test "terminal:open-in-project starts the project's shell in its root, named after the project, and shows it again after"
  (show! alpha)
  (open-in-project! #f)
  (check-equal? "*terminal: alpha*" (shown-name))
  (check-equal? (path "alpha/") (terminal:directory (shown)))
  (terminal-test:wait-for (shown) "$ ")
  (show! beta)
  (open-in-project! #f)
  (check-equal? "*terminal: beta*" (shown-name))
  (check-equal? (path "beta/") (terminal:directory (shown)))
  (show! alpha)
  (open-in-project! #f)
  (check-equal? "*terminal: alpha*" (shown-name))
  (open-in-project! '(4))
  (check-equal? "*terminal: alpha*<2>" (shown-name))
  (show! alpha)
  (open-in-project! #f)
  (check-equal? "*terminal: alpha*<2>" (shown-name))
  (open-in-project! 1)
  (check-equal? "*terminal: alpha*" (shown-name)))

(test "terminal:open lists every shell, so it can return to a project's"
  (show! (buffers:find "notes"))
  (open! #f)
  (check-equal? "*terminal: alpha*" (shown-name)))

(test "outside a project terminal:open-in-project asks for the project's folder"
  (let ([asked '()])
    (show! (buffers:find "notes"))
    (options:with ([ask:file-name-reader (lambda (question . folder) (set! asked (cons question asked)) "~/beta/")])
      (open-in-project! #f))
    (check-equal? '("Project folder: ") asked)
    (check-equal? "*terminal: beta*" (shown-name))))

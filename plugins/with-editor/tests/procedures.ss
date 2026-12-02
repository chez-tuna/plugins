(import (tuna) (test) (test-runner) (processes) (program-requests) (with-editor) (with-editor-test))

(define (read-file name)
  (call-with-input-file (with-editor-test:home-path name) get-string-all))

(define (edit! environment file)
  (let ([requests (program-requests:output-wrapper)] [status (box #f)] [ignore (lambda (bytes end) (void))])
    (processes:start "sh" (list "-c" (string-append (cdr (assoc "GIT_SEQUENCE_EDITOR" environment)) " \"$1\"") "sh" file)
      (requests ignore) (lambda (s) (set-box! status s))
      (processes:options [directory (with-editor-test:home-path "")]
                         [environment (append environment (program-requests:environment) (list (cons "XDG_RUNTIME_DIR" (getenv "TMPDIR"))))])
      (requests ignore))
    (test-runner:wait-until (lambda () (unbox status)))
    (unbox status)))

(test "a request through with-editor:procedure-environment calls the procedure with the file's path, opens no buffer, and the program goes on with 0"
  (with-editor-test:write-file! "todo" "pick 1\n")
  (let* ([shown (with-editor-test:shown)]
         [env (with-editor:procedure-environment "GIT_SEQUENCE_EDITOR"
                (lambda (path)
                  (call-with-output-file path (lambda (p) (put-string p (string-append "edit 1\n" path "\n"))) 'replace)))])
    (check-equal? 0 (edit! env "todo"))
    (check-equal? (string-append "edit 1\n" (with-editor-test:home-path "todo") "\n") (read-file "todo"))
    (check-equal? shown (with-editor-test:shown))
    (check-equal? '() (with-editor-test:request-folders))))

(test "a procedure that raises refuses the request, so the program gives up; the raise is reported"
  (with-editor-test:write-file! "todo" "pick 1\n")
  (let ([env (with-editor:procedure-environment "GIT_SEQUENCE_EDITOR" (lambda (path) (error 'edit "no such commit")))]
        [reported '()])
    (let ([keep (lambda (next c) (set! reported (cons (condition-message c) reported)))])
      (advice-add! report keep)
      (let ([status (edit! env "todo")])
        (advice-remove! report keep)
        (check-equal? 1 status)))
    (check-equal? '("no such commit") reported)
    (check-equal? "pick 1\n" (read-file "todo"))))

(test "an environment answers its first request; a second through it is refused"
  (with-editor-test:write-file! "todo" "pick 1\n")
  (let* ([calls 0] [env (with-editor:procedure-environment "GIT_SEQUENCE_EDITOR" (lambda (path) (set! calls (+ calls 1))))])
    (check-equal? 0 (edit! env "todo"))
    (check-equal? 1 (edit! env "todo"))
    (check-equal? 1 calls)))

(test "with-editor:procedure-environment checks its arguments"
  (check-raises assertion-violation? (with-editor:procedure-environment "" (lambda (path) (void))))
  (check-raises assertion-violation? (with-editor:procedure-environment "GIT_SEQUENCE_EDITOR" "true")))

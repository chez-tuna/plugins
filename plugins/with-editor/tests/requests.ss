(import (tuna) (test) (test-user) (test-runner) (buffers) (document) (views) (layout) (files) (processes) (program-requests)
        (with-editor) (with-editor-test))

(define launcher (with-editor-test:home-path ".cache/tuna/request-edit"))

(define (text b) (document:text (buffers:document b)))

;; The edit launcher run as git runs GIT_EDITOR, from a folder, through
;; one wrapper on both of its streams.
(define (edit! folder file)
  (let* ([requests (program-requests:output-wrapper)] [status (box #f)] [received '()]
         [keep (lambda (bytes end) (unless (eof-object? bytes) (set! received (cons (utf8->string bytes) received))))])
    (values
      (processes:start "sh" (list "-c" (string-append (cdr (assoc "EDITOR" (with-editor:environment "EDITOR"))) " \"$1\"") "sh" file)
        (requests keep) (lambda (s) (set-box! status s))
        (processes:options [directory folder] [environment (with-editor-test:environment "EDITOR")])
        (requests keep))
      status
      (lambda () (apply string-append (reverse received))))))

(test "with-editor:environment names the edit launcher, quoted for the shell, and nothing more"
  (check-equal? (list (cons "GIT_EDITOR" (string-append "'" launcher "'"))) (with-editor:environment "GIT_EDITOR"))
  (check (file-exists? launcher))
  (check-raises assertion-violation? (with-editor:environment ""))
  (check-raises assertion-violation? (with-editor:environment 'EDITOR)))

(test "a file whose name holds spaces and semicolons, relative to the program's folder, opens; C-c C-c lets the program end with 0, and the request leaves no output"
  (mkdir (with-editor-test:home-path "sub"))
  (with-editor-test:write-file! "sub/a b;c.txt" "odd\n")
  (let-values ([(process status output) (edit! (with-editor-test:home-path "sub") "a b;c.txt")])
    (let ([b (with-editor-test:wait-until-shown "a b;c.txt")])
      (check-equal? (with-editor-test:home-path "sub/a b;c.txt") (files:path b))
      (test-user:press! "C-c C-c")
      (test-runner:wait-until (lambda () (unbox status)))
      (check-equal? '(0 "") (list (unbox status) (output)))
      (check-equal? '() (with-editor-test:request-folders)))))

(test "when the program has ended, C-c C-c saves and says so, and the buffer stays; a later request for the file reads it again"
  (with-editor-test:write-file! "sub/notes.txt" "fresh\n")
  (let-values ([(process status output) (edit! (with-editor-test:home-path "sub") "notes.txt")])
    (let ([notes (with-editor-test:wait-until-shown "notes.txt")])
      (buffers:replace! notes 1 1 "stale ")
      (processes:stop! process)
      (test-runner:wait-until (lambda () (unbox status)))
      (with-editor-test:take-said!)
      (test-user:press! "C-c C-c")
      (check-equal? '("Wrote ~/sub/notes.txt" "The program that asked for this file has ended") (with-editor-test:take-said! 2))
      (check-equal? '(#t "stale fresh\n") (list (buffers:live? notes) (text notes)))
      (with-editor-test:write-file! "sub/notes.txt" "rewritten\n")
      (let-values ([(process status output) (edit! (with-editor-test:home-path "sub") "notes.txt")])
        (test-runner:wait-until (lambda () (equal? "rewritten\n" (text notes))))
        (test-user:press! "C-c C-k")
        (test-runner:wait-until (lambda () (unbox status)))
        (check-equal? 1 (unbox status))))))

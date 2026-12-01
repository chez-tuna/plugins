(import (tuna) (test) (test-runner) (test-user) (options) (keys) (buffers) (document) (views) (layout) (files) (ask)
        (completion) (projects) (project-commands) (replace) (completion-test picking) (minibuffer-test screen))

(define (home path) (string-append (getenv "HOME") "/" path))

(define (write-file! path text)
  (call-with-output-file (home path) (lambda (p) (put-string p text)) 'replace))

(mkdir (home "shop"))
(mkdir (home "shop/sub"))
(write-file! "shop/.project" "")
(write-file! "shop/z.txt" "x3\n")
(write-file! "shop/sub/b.txt" "x2 x9\n")
(write-file! "shop/notes.txt" "none\n")
(write-file! "shop/a.txt" "x1\n")
(options:set! projects:extra-root-markers '(".project"))

(define said '())

;; ask's own writer reports each message as a warning, which would fail
;; the test file.
(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(define (shown) (buffers:name (views:buffer (layout:selected-view))))

(define (text-of name)
  (let ([b (files:buffer-visiting (home name))])
    (and b (buffers:text-between (buffers:document b) 0 (document:length (buffers:document b))))))

(define (asked-in! name)
  (test-runner:wait-until (lambda () (and (replace:current (test-user:client)) (string=? name (shown)))))
  (keys:prompt (test-user:client)))

(test "C-x p r reads a regexp and its replacement, then asks about each match in each of the project's files holding one, in the order of their paths"
  (layout:switch-to-buffer (files:visit (home "shop/notes.txt")))
  (test-user:press! "C-x p r")
  (check-equal? '("Query replace (regexp): ") (minibuffer-test/screen:questions))
  (test-user:type! "x[0-9]")
  (test-user:press! "RET")
  (check-equal? '("Query replace (regexp) x[0-9] with: ") (minibuffer-test/screen:questions))
  (test-user:type! "y")
  (test-user:press! "RET")
  (check-equal? (list "Query replacing regexp x[0-9] with y: (? for help) ") (asked-in! "a.txt"))
  (test-user:press! "y")
  (check-equal? (list "Query replacing regexp x[0-9] with y: (? for help) ") (asked-in! "b.txt"))
  (test-user:press! "y N")
  (asked-in! "z.txt")
  (set! said '())
  (completion-test/picking:press-until-ended! "y" project-commands:query-replace-regexp)
  (check-equal? (list "y\n" "y x9\n" "y\n" #f "none\n")
                (list (text-of "shop/a.txt") (text-of "shop/sub/b.txt") (text-of "shop/z.txt") (replace:current (test-user:client))
                      (text-of "shop/notes.txt")))
  (check-equal? "Replaced 3 occurrences in 3 files" (car said))
  (check-equal? '(("x[0-9]" . "y")) (list-head (replace:history) 1)))

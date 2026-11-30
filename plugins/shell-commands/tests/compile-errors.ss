(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (layout-split) (files) (runs)
        (shell-commands) (shell-commands-test))

(advice-add! shell-commands:save-buffers (lambda (next) (void)))

(options:set! runs:follow-output? #t)

(shell-commands-test:folder! "proj")
(shell-commands-test:write-file! "proj/a.c" "int a;\nint b = c;\n")
(shell-commands-test:write-file! "proj/b.c" "1\n2\n3\n")

(define a (files:visit "~/proj/a.c"))

(define (place)
  (let* ([v (layout:selected-view)] [b (views:buffer v)]
         [doc (buffers:document b)] [p (views:point v)] [line (document:line doc p)])
    (list (buffers:name b) line (- p (document:line-start doc line)))))

(define (visited expected)
  (test-runner:wait-until (lambda () (equal? (place) expected)))
  (place))

(test "with runs:follow-output? on, M-g n after compile visits the first error, then the second, though the build's view follows the output"
  (layout:switch-to-buffer a)
  (shell-commands-test:run shell-commands:compile "printf 'a.c:2:9: error: one\\nb.c:3:1: error: two\\n'")
  (shell-commands-test:ended (buffers:find "*compilation*"))
  (test-user:press! "M-g n")
  (check-equal? '("a.c" 2 8) (visited '("a.c" 2 8)))
  (test-user:press! "M-g n")
  (check-equal? '("b.c" 3 0) (visited '("b.c" 3 0))))

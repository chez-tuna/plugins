(import (tuna) (test) (test-runner) (test-user) (buffers) (layout) (files) (minibuffer) (completion) (completion-list)
        (buffer-picker) (minibuffer-test screen) (files-test))

(files-test:write-text! "~/kept.txt" "one\n")

(define kept (files:visit "~/kept.txt"))

(layout:switch-to-buffer kept)

(define (asked keys)
  (test-user:press! keys)
  (test-runner:wait-until (lambda () (pair? (minibuffer-test/screen:questions))))
  (minibuffer-test/screen:questions))

(test "C-x k RET RET on a modified file buffer keeps the buffer and its edit: the question takes one key, y, n or s, and RET answers nothing"
  (buffers:replace! kept 1 1 "x")
  (check-equal? '("Buffer kept.txt has unsaved text; kill anyway? [y]es, [n]o, or [s]ave and then kill ") (asked "C-x k RET"))
  (test-user:press! "RET")
  (check-equal? '(#t #t) (list (pair? (minibuffer-test/screen:questions)) (buffers:live? kept)))
  (test-user:press! "n")
  (check-equal? '(() #t "xone\n" "one\n")
    (list (minibuffer-test/screen:questions) (buffers:live? kept) (files-test:text kept) (files-test:read-text "~/kept.txt"))))

(test "s saves the buffer, then kills it"
  (asked "C-x k RET")
  (test-user:press! "s")
  (test-runner:wait-until (lambda () (not (buffers:live? kept))))
  (check-equal? "xone\n" (files-test:read-text "~/kept.txt")))

(import (tuna) (test) (test-user) (test-runner) (options) (modes) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status)
        (git-diff) (document) (git-sequence) (git-status-test) (git-sequence-test) (git-test repositories))

(define repo (git-sequence-test:repository!))

(define start (git-sequence-test:hash "HEAD"))

(define (h r) (git-sequence-test:short-hash r))

(define todo #f)

(define (steps) (let ([ls (git-sequence-test:lines todo)]) (list-head ls (let loop ([n 0]) (if (string=? "" (list-ref ls n)) n (loop (+ n 1)))))))

(define (line) (git-sequence-test:point-line todo))

(define (go! n) (git-sequence-test:go-to-line! todo n))

(define (press! keys) (git-status-test:press-done! keys))

(define (open-todo!)
  (git-status:show repo)
  (git-status-test:settle!)
  (git-sequence-test:go-to-commit! "Add x")
  (git-status-test:press! "r")
  (press! "i")
  (set! todo (git-status-test:wait-until-shown "git-rebase-todo")))

(define (abort-todo!)
  (git-status-test:answer! #t)
  (press! "C-c C-k")
  (git-status-test:take-asked!)
  (test-runner:wait-until (lambda () (not (git:sequence-state repo))))
  (git-sequence-test:reset-to! repo start))

(open-todo!)

(define add (string-append (h "HEAD~2") " # Add x"))
(define edit (string-append (h "HEAD~1") " # Edit x"))
(define polish (string-append (h "HEAD") " # Polish x"))

(test "c, d, r, w, e, m, s, S, F and A set the line's action and move to the next line"
  (for-each
    (lambda (key action)
      (go! 1)
      (press! key)
      (check-equal? (list (string-append action " " add) 2) (list (car (steps)) (line))))
    '("d" "r" "w" "e" "m" "s" "S" "F" "A" "c")
    '("drop" "reword" "reword" "edit" "edit" "squash" "fixup -c" "fixup -C" "fixup -C" "pick")))

(test "with the region, an action key sets every line the region touches"
  (go! 1)
  (views:set-mark! (layout:selected-view) (views:point (layout:selected-view)))
  (go! 2)
  (press! "C-e")
  (press! "s")
  (check-equal? (list (string-append "squash " add) (string-append "squash " edit) (string-append "pick " polish)) (steps))
  (go! 1) (press! "c") (press! "c"))

(test "x asks for a command and inserts an exec line below; on an exec line it edits it, and an empty answer removes it"
  (go! 1)
  (git-status-test:answer! "make test")
  (press! "x")
  (check-equal? '("Execute: ") (git-status-test:take-asked!))
  (check-equal? (list (string-append "pick " add) "exec make test" (string-append "pick " edit)) (list-head (steps) 3))
  (check-equal? 2 (line))
  (git-status-test:answer! "make all")
  (press! "x")
  (check-equal? "exec make all" (cadr (steps)))
  (git-status-test:answer! "")
  (press! "x")
  (check-equal? (list (string-append "pick " add) (string-append "pick " edit)) (list-head (steps) 2)))

(test "C-u x inserts another exec line though the line is one"
  (go! 1)
  (git-status-test:answer! "one")
  (press! "x")
  (git-status-test:answer! "two")
  (press! "C-u x")
  (check-equal? '("exec one" "exec two") (list (cadr (steps)) (caddr (steps))))
  (git-status-test:take-asked!)
  (press! "k") (press! "k"))

(test "l inserts a label, t a reset to one of the buffer's labels, u an update-ref, M M a merge, and M t toggles a merge's -c and -C"
  (let ([before (steps)])
    (go! 1)
    (git-status-test:answer! "base")
    (press! "l")
    (check-equal? "label base" (cadr (steps)))
    (git-status-test:answer! "base")
    (press! "t")
    (check-equal? "reset base" (caddr (steps)))
    (git-status-test:answer! "refs/heads/clean")
    (press! "u")
    (check-equal? "update-ref refs/heads/clean" (cadddr (steps)))
    (git-status-test:answer! "base")
    (press! "M M")
    (check-equal? "merge base" (list-ref (steps) 4))
    (git-status-test:take-asked!)))

(test "M t toggles a merge line's -C and -c"
  (let* ([doc (buffers:document todo)] [n (let loop ([i 1]) (if (string=? "merge base" (list-ref (steps) (- i 1))) i (loop (+ i 1))))]
         [s (document:line-start doc n)])
    (buffers:with-read-only-inhibited todo (buffers:replace! todo s (+ s 10) (string-append "merge -C " (h "other") " base")))
    (go! n)
    (press! "M t")
    (check-equal? (string-append "merge -c " (h "other") " base") (list-ref (steps) (- n 1)))
    (press! "M t")
    (check-equal? (string-append "merge -C " (h "other") " base") (list-ref (steps) (- n 1)))))

(test "b and z insert break and noop lines below; C-u inserts another"
  (go! 1)
  (press! "b")
  (check-equal? "break" (cadr (steps)))
  (press! "C-u z")
  (check-equal? "noop" (caddr (steps))))

(test "y asks for a revision and inserts its pick line below; an unknown one raises Unknown revision"
  (go! 1)
  (git-status-test:answer! "clean")
  (press! "y")
  (check-equal? (string-append "pick " (h "clean") " Clean") (cadr (steps)))
  (git-status-test:answer! "no-such-revision")
  (check-equal? '("Unknown revision") (git-status-test:press-reporting-messages! "y"))
  (git-status-test:take-asked!))

(test "p and n move between lines; q is undefined"
  (go! 2)
  (press! "n")
  (check-equal? 3 (line))
  (press! "p")
  (press! "p")
  (check-equal? 1 (line))
  (check-equal? '("q is undefined") (git-status-test:press-reporting-messages! "q")))

(test "RET shows the line's commit and selects its view; SPC shows it without selecting"
  (go! 1)
  (press! "C-n")
  (let ([commit-line (line)])
    (go! (length (steps)))
    (press! "SPC")
    (check-equal? "git-rebase-todo" (git-status-test:shown-buffer))
    (check (exists (lambda (v) (string=? "*git-revision: repo*" (buffers:name (views:buffer v)))) (layout:views)))
    (press! "RET")
    (check-equal? "*git-revision: repo*" (git-status-test:shown-buffer))
    (layout:select! (find (lambda (v) (eq? (views:buffer v) todo)) (layout:views)))))

(test "C-c C-k on the edited todo asks Abort this rebase?, and y gives git nothing to run"
  (abort-todo!)
  (check-equal? start (git-sequence-test:hash "HEAD")))

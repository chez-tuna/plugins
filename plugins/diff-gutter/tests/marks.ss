(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (options) (editing) (repeat)
        (diff-gutter) (diff-gutter-test))

(define committed "L1 ada\nL3 bob\nL4\nL5 bob\nL6\nL7\nL8\n")
(define staged "L1 ada\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8\n")
(define worktree "L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\n")

(define b (diff-gutter-test:visit! "lib.py" worktree committed staged))

(define (messages-during keys)
  (map condition-message (test-runner:reports-during (lambda () (diff-gutter-test:press! keys)))))

(test "every difference among the buffer, the staged text and the committed text is a hunk: line 1 changed, line 3 staged, line 6 added, a deletion after line 7"
  (check-equal? '((1 changed #f) (3 changed #t) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b))
  (check-equal? '((1 "changed" #f #f) (3 "changed" #t #t) (6 "added" #f #f) (8 "deleted" #f #f)) (diff-gutter-test:marks)))

(test "a hunk's old text is the staged text's lines for an unstaged hunk and the committed text's for a staged one"
  (check-equal? '("L1 ada\n" "L4\n" "" "L8\n") (map diff-gutter:hunk-old-text (diff-gutter:hunks b))))

(test "diff-gutter:staged-style filled draws a staged hunk's mark as an unstaged one"
  (options:set! diff-gutter:staged-style (diff-gutter:staged-look filled))
  (check-equal? '(3 "changed" #t #f) (cadr (diff-gutter-test:marks)))
  (options:unset! diff-gutter:staged-style))

(test "typing on a line marks it changed once the diff returns; the line joins the changes beside it into one unstaged hunk"
  (diff-gutter-test:go-to-line! b 2)
  (test-user:type! "x")
  (check-equal? '((1 changed #f) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b))
  (check-equal? '((1 "changed" #f #f) (2 "changed" #f #f) (3 "changed" #f #f) (6 "added" #f #f) (8 "deleted" #f #f))
                (diff-gutter-test:marks))
  (diff-gutter-test:press! "C-/")
  (check-equal? '((1 changed #f) (3 changed #t) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b)))

(test "an edit moves the hunks below it with their lines at once, before the diff returns"
  (let ([before (map diff-gutter:hunk-start (diff-gutter:hunks b))])
    (buffers:insert! b (document:line-start (buffers:document b) 2) "inserted\n")
    (check-equal? (map (lambda (p) (if (> p 8) (+ p 9) p)) before) (map diff-gutter:hunk-start (diff-gutter:hunks b)))
    (diff-gutter-test:press! "C-/")
    (check-equal? '((1 changed #f) (3 changed #t) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b))))

(test "a save and a revert read the base again and mark again"
  (let ([before (diff-gutter-test:finds b)])
    (diff-gutter-test:go-to-line! b 5)
    (test-user:type! "z")
    (files:save-buffer b)
    (diff-gutter:current-hunks b)
    (check-equal? (+ before 1) (diff-gutter-test:finds b))
    (call-with-output-file (diff-gutter-test:path "lib.py") (lambda (p) (put-string p worktree)) 'replace)
    (files:revert-from-file b)
    (diff-gutter:current-hunks b)
    (check-equal? (+ before 2) (diff-gutter-test:finds b))
    (check-equal? worktree (diff-gutter-test:text b))))

(test "diff-gutter:refresh-base! reads the base again, so a change to the staged text shows"
  (diff-gutter-test:set-staged! b committed)
  (diff-gutter:refresh-base! b)
  (check-equal? '((1 changed #f) (3 changed #f) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b))
  (diff-gutter-test:set-staged! b staged)
  (diff-gutter:refresh-base! b)
  (check-equal? '((1 changed #f) (3 changed #t) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b)))

(define (point-line) (diff-gutter-test:line-of b (views:point (layout:selected-view))))

(test "C-x v ] goes to the next hunk's first line and ] repeats it; past the last, No further hunks found"
  (diff-gutter-test:go-to-line! b 1)
  (diff-gutter-test:press! "C-x v ]")
  (check-equal? 3 (point-line))
  (diff-gutter-test:press! "]")
  (check-equal? 6 (point-line))
  (diff-gutter-test:press! "]")
  (check-equal? 8 (point-line))
  (check-equal? '("No further hunks found") (messages-during "C-x v ]")))

(test "C-x v [ goes to the previous hunk's first line, from inside a hunk to its own start; before the first, No further hunks found"
  (diff-gutter-test:go-to-line! b 6)
  (views:set-point! (layout:selected-view) (+ (views:point (layout:selected-view)) 2))
  (diff-gutter-test:press! "C-x v [")
  (check-equal? 6 (point-line))
  (diff-gutter-test:press! "[")
  (check-equal? 3 (point-line))
  (diff-gutter-test:press! "[")
  (check-equal? 1 (point-line))
  (check-equal? '("No further hunks found") (messages-during "C-x v [")))

(test "a file whose committed text is missing, added to the index, is all added and staged"
  (let ([fresh (diff-gutter-test:visit! "fresh.py" "one\ntwo\n" #f "one\ntwo\n")])
    (check-equal? '((1 added #t)) (diff-gutter-test:hunks fresh))
    (check-equal? '((1 "added" #t #t) (2 "added" #t #t)) (diff-gutter-test:marks))
    (layout:switch-to-buffer b)))

(test "a file with CR LF ends and a byte-order mark compares as its text"
  (let ([marked (diff-gutter-test:visit! "marked.txt" "\xFEFF;a\r\nb\r\n" "\xFEFF;a\r\nb\r\n" "\xFEFF;a\r\nb\r\n")])
    (check-equal? '() (diff-gutter-test:hunks marked))
    (check (diff-gutter-test:gutter-drawn?))
    (layout:switch-to-buffer b)))

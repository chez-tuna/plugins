(import (tuna) (test) (test-user) (options) (buffers) (document) (views) (layout) (layout-split) (files) (next-error) (diff-mode) (diff-mode-test))

(diff-mode-test:write! "p/src/a.txt" "one\nTWO\nthree\nfour\nfive\nsix\nSEVEN\neight\n")

(define patch
  (string-append
    "diff --git a/src/a.txt b/src/a.txt\n--- a/src/a.txt\n+++ b/src/a.txt\n"
    "@@ -1,3 +1,3 @@\n one\n-two\n+TWO\n three\n"
    "@@ -6,3 +6,3 @@\n six\n-seven\n+SEVEN\n eight\n"))

(diff-mode-test:write! "p/x.diff" patch)

(define diff (diff-mode-test:visit! "p/x.diff"))

(define (shown-name) (buffers:name (diff-mode-test:buffer)))

(define (back!)
  (layout:switch-to-buffer diff)
  (layout:select! (car (filter (lambda (v) (eq? (views:buffer v) diff)) (layout:views)))))

(define (visited-place)
  (list (shown-name) (diff-mode-test:point-line)
        (- (views:point (diff-mode-test:view)) (diff-mode-test:line-start (diff-mode-test:point-line)))))

(test "C-c C-c on an added line visits the new file at that line and column, the a/ and b/ prefixes dropped"
  (diff-mode-test:go-to-line! 7)
  (views:set-point! (diff-mode-test:view) (+ 2 (views:point (diff-mode-test:view))))
  (diff-mode-test:press! "C-c C-c")
  (check-equal? '("a.txt" 2 1) (visited-place)))

(test "M-RET and M-o do the same, on a context line"
  (for-each
    (lambda (key)
      (back!)
      (diff-mode-test:go-to-line! 13)
      (diff-mode-test:press! key)
      (check-equal? (list key "a.txt" 8 0) (cons key (visited-place))))
    '("M-RET" "M-o")))

(test "on a removed line of a hunk already applied, the line it became"
  (back!)
  (diff-mode-test:go-to-line! 6)
  (diff-mode-test:press! "C-c C-c")
  (check-equal? '("a.txt" 2 0) (visited-place)))

(test "with diff-mode:old-revision set, a removed line with C-u visits the old side's buffer it gives"
  (let ([old (buffers:make (buffers:free-name "a.txt.~HEAD~") "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\n")] [asked '()])
    (back!)
    (buffers:with-buffer diff
      (options:set-local! diff-mode:old-revision (lambda (file side) (set! asked (list (path-last file) side)) old)))
    (diff-mode-test:go-to-line! 11)
    (diff-mode-test:press! "C-u C-c C-c")
    (check-equal? (list (list "a.txt" (diff-mode:side old)) (buffers:name old) 7 0) (cons asked (visited-place)))
    (back!)
    (buffers:with-buffer diff (options:unset-local! diff-mode:old-revision))))

(test "with diff-mode:old-revision set, C-u on a line that is not removed asks it for the new side, and visits the file when it gives none"
  (let ([asked '()])
    (back!)
    (buffers:with-buffer diff
      (options:set-local! diff-mode:old-revision (lambda (file side) (set! asked (list (path-last file) side)) #f)))
    (diff-mode-test:go-to-line! 13)
    (diff-mode-test:press! "C-u C-c C-c")
    (check-equal? (list (list "a.txt" (diff-mode:side new)) "a.txt" 8) (list asked (shown-name) (diff-mode-test:point-line)))
    (back!)
    (buffers:with-buffer diff (options:unset-local! diff-mode:old-revision))))

(test "C-u C-u toggles diff-mode:jump-to-old-file? for the session"
  (back!)
  (diff-mode-test:go-to-line! 7)
  (diff-mode-test:press! "C-u C-u C-c C-c")
  (check (diff-mode:jump-to-old-file?))
  (back!)
  (diff-mode-test:press! "C-u C-u C-c C-c")
  (check (not (diff-mode:jump-to-old-file?))))

(test "a file the headers name that is not there is asked for with Use file"
  (diff-mode-test:write! "p/y.diff" "--- a/gone.txt\n+++ b/gone.txt\n@@ -1,2 +1,2 @@\n one\n-two\n+TWO\n")
  (diff-mode-test:visit! "p/y.diff")
  (diff-mode-test:go-to-line! 5)
  (diff-mode-test:answer! (diff-mode-test:path "p/src/a.txt"))
  (diff-mode-test:press! "C-c C-c")
  (check-equal? (list (list (string-append "Use file " (diff-mode-test:path "p/b/gone.txt") ": ")) "a.txt" 2)
                (list (diff-mode-test:take-asked!) (shown-name) (diff-mode-test:point-line))))

(test "a .rej file applies to the file of its name less .rej"
  (diff-mode-test:write! "p/src/a.txt.rej" "--- elsewhere/z.txt\n+++ elsewhere/z.txt\n@@ -5,3 +5,3 @@\n five\n-six\n+SIX\n")
  (diff-mode-test:visit! "p/src/a.txt.rej")
  (diff-mode-test:go-to-line! 4)
  (diff-mode-test:press! "C-c C-c")
  (check-equal? '("a.txt" 5 0) (visited-place)))

(test "M-g n moves through the hunks, visiting each one's source"
  (back!)
  (diff-mode-test:go-to-line! 1)
  (next-error:select-buffer diff)
  (diff-mode-test:press! "M-g n")
  (check-equal? '("a.txt" 1) (list (shown-name) (diff-mode-test:point-line)))
  (diff-mode-test:press! "M-g n")
  (check-equal? '("a.txt" 6) (list (shown-name) (diff-mode-test:point-line))))

(test "mouse-2 on a diff line visits its source as C-c C-c does"
  (back!)
  (diff-mode-test:go-to-line! 12)
  (test-user:settle)
  (diff-mode-test:go-to-line! 1)
  (test-user:click! (diff-mode-test:view) (+ 2 (diff-mode-test:line-start 12)) "<mouse-2>")
  (check-equal? '("a.txt" 7 1) (visited-place)))

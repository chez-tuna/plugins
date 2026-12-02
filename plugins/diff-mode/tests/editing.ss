(import (tuna) (test) (options) (buffers) (document) (views) (layout) (files) (editing) (undo) (diff-mode) (diff-mode-test))

(define patch
  (string-append
    "diff --git a/a.txt b/a.txt\n--- a/a.txt\n+++ b/a.txt\n"
    "@@ -1,6 +1,6 @@ fn\n one\n-two\n+TWO\n three\n four\n-five\n+FIVE\n six\n"))

(define (fresh! name text)
  (diff-mode-test:write! name text)
  (diff-mode-test:visit! name))

(test "C-c C-r reverses the buffer's diffs: --- and +++ swapped, the line signs swapped, removed lines first, the ranges swapped"
  (fresh! "r.diff" (string-append patch "@@ -10,2 +10,3 @@\n ten\n+half\n eleven\n"))
  (diff-mode-test:press! "C-c C-r")
  (check-equal?
    (string-append "diff --git a/a.txt b/a.txt\n--- b/a.txt\n+++ a/a.txt\n"
                   "@@ -1,6 +1,6 @@\n one\n-TWO\n+two\n three\n four\n-FIVE\n+five\n six\n"
                   "@@ -10,3 +10,2 @@\n ten\n-half\n eleven\n")
    (diff-mode-test:text)))

(test "C-c C-r moves a run's removed lines after its added ones only when they came first, as Emacs's does"
  (fresh! "r3.diff" "--- a/x\n+++ b/x\n@@ -1,3 +1,3 @@\n ctx\n-a\n+b\n-c\n+d\n\\ No newline at end of file\n")
  (diff-mode-test:press! "C-c C-r")
  (check-equal? "--- b/x\n+++ a/x\n@@ -1,3 +1,3 @@\n ctx\n-b\n+c\n-d\n\\ No newline at end of file\n+a\n" (diff-mode-test:text)))

(test "with the region, C-c C-r reverses only the hunks it holds"
  (fresh! "r2.diff" (string-append patch "@@ -10,2 +10,3 @@\n ten\n+half\n eleven\n"))
  (diff-mode-test:go-to-line! 13)
  (views:set-mark! (diff-mode-test:view) (views:point (diff-mode-test:view)))
  (diff-mode-test:go-to-line! 17)
  (diff-mode-test:press! "C-c C-r")
  (check-equal? (string-append patch "@@ -10,3 +10,2 @@\n ten\n-half\n eleven\n") (diff-mode-test:text)))

(test "C-c C-s splits the hunk at point's line into two, each header counting its own lines"
  (fresh! "s.diff" patch)
  (diff-mode-test:go-to-line! 9)
  (diff-mode-test:press! "C-c C-s")
  (check-equal?
    (string-append "diff --git a/a.txt b/a.txt\n--- a/a.txt\n+++ b/a.txt\n"
                   "@@ -1,3 +1,3 @@ fn\n one\n-two\n+TWO\n three\n@@ -4,3 +4,3 @@\n four\n-five\n+FIVE\n six\n")
    (diff-mode-test:text))
  (diff-mode-test:go-to-line! 4)
  (check-equal? '("Can't split at the beginning of a hunk") (diff-mode-test:reported "C-c C-s")))

(test "an edit inside a hunk rewrites its header's counts after the command, and one undo takes back both"
  (let ([b (fresh! "e.diff" patch)])
    (diff-mode-test:go-to-line! 9)
    (diff-mode-test:press! "C-o")
    (diff-mode-test:press! "+")
    (check-equal? "@@ -1,6 +1,7 @@ fn" (begin (diff-mode-test:go-to-line! 4) (diff-mode-test:line-text)))
    (diff-mode-test:go-to-line! 10)
    (diff-mode-test:press! "C-k C-k")
    (check-equal? "@@ -1,5 +1,6 @@ fn" (begin (diff-mode-test:go-to-line! 4) (diff-mode-test:line-text)))
    (diff-mode-test:press! "C-/")
    (check-equal? "@@ -1,6 +1,7 @@ fn" (begin (diff-mode-test:go-to-line! 4) (diff-mode-test:line-text)))))

(test "an edit of the header itself is left as typed"
  (fresh! "h.diff" patch)
  (diff-mode-test:go-to-line! 4)
  (views:set-point! (diff-mode-test:view) (+ 8 (views:point (diff-mode-test:view))))
  (diff-mode-test:press! "9")
  (check-equal? "@@ -1,6 9+1,6 @@ fn" (diff-mode-test:line-text)))

(test "with diff-mode:update-headers? #f, the counts are rewritten when the buffer is saved"
  (options:set! diff-mode:update-headers? #f)
  (let ([b (fresh! "f.diff" patch)])
    (diff-mode-test:go-to-line! 8)
    (diff-mode-test:press! "C-k C-k")
    (check-equal? "@@ -1,6 +1,6 @@ fn" (begin (diff-mode-test:go-to-line! 4) (diff-mode-test:line-text)))
    (diff-mode-test:press! "C-x C-s")
    (check-equal? "@@ -1,5 +1,5 @@ fn" (begin (diff-mode-test:go-to-line! 4) (diff-mode-test:line-text)))
    (check-equal? (string-append "diff --git a/a.txt b/a.txt\n--- a/a.txt\n+++ b/a.txt\n"
                                 "@@ -1,5 +1,5 @@ fn\n one\n-two\n+TWO\n four\n-five\n+FIVE\n six\n")
                  (diff-mode-test:read "f.diff")))
  (options:unset! diff-mode:update-headers?))

(test "the header fix counts a git patch's hunk up to its -- signature line, and a hunk up to the empty lines that end the buffer"
  (fresh! "g.patch" (string-append "From: Ada\n---\ndiff --git a/a.txt b/a.txt\n--- a/a.txt\n+++ b/a.txt\n"
                                   "@@ -1,2 +1,2 @@\n one\n-two\n+TWO\n-- \n2.53.0\n"))
  (diff-mode-test:go-to-line! 10)
  (diff-mode-test:press! "C-o")
  (diff-mode-test:press! "+")
  (check-equal? "@@ -1,2 +1,3 @@" (begin (diff-mode-test:go-to-line! 6) (diff-mode-test:line-text)))
  (fresh! "trailing.diff" "--- a/a.txt\n+++ b/a.txt\n@@ -1,2 +1,2 @@\n one\n-two\n+TWO\n\n\n")
  (diff-mode-test:go-to-line! 7)
  (diff-mode-test:press! "C-o")
  (diff-mode-test:press! "+")
  (check-equal? "@@ -1,2 +1,3 @@" (begin (diff-mode-test:go-to-line! 3) (diff-mode-test:line-text))))

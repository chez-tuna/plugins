(import (tuna) (test) (options) (buffers) (views) (layout) (modes) (files) (diff-mode) (diff-mode-test))

(define two-files
  (string-append
    "From: Ada\nSubject: change\n\n"
    "diff --git a/a.txt b/a.txt\nindex 1111111..2222222 100644\n--- a/a.txt\n+++ b/a.txt\n"
    "@@ -1,3 +1,3 @@\n one\n-two\n+TWO\n three\n"
    "@@ -10,2 +10,3 @@ section\n ten\n+ten and a half\n eleven\n"
    "diff --git a/b.txt b/b.txt\nindex 3333333..4444444 100644\n--- a/b.txt\n+++ b/b.txt\n"
    "@@ -1 +1 @@\n-bee\n+BEE\n"))

(diff-mode-test:write! "two.diff" two-files)

(test "every diff file extension opens in diff-mode:mode, editable"
  (for-each
    (lambda (name)
      (diff-mode-test:write! name two-files)
      (let ([b (diff-mode-test:visit! name)])
        (check-equal? (list name diff-mode:mode #f) (list name (modes:major-mode b) (buffers:read-only? b)))))
    '("x.diff" "x.diffs" "x.patch" "x.rej" "x.dif" "x.pat")))

(define (line-of n) (begin (diff-mode-test:go-to-line! n) (diff-mode-test:line-text)))

(diff-mode-test:visit! "two.diff")

(test "M-n moves to the next hunk's header, a count that many; M-p back; past the last, No next hunk"
  (diff-mode-test:press! "M-n")
  (check-equal? "@@ -1,3 +1,3 @@" (diff-mode-test:line-text))
  (diff-mode-test:press! "M-n")
  (check-equal? "@@ -10,2 +10,3 @@ section" (diff-mode-test:line-text))
  (diff-mode-test:press! "M-p")
  (check-equal? "@@ -1,3 +1,3 @@" (diff-mode-test:line-text))
  (diff-mode-test:press! "M-2 M-n")
  (check-equal? "@@ -1 +1 @@" (diff-mode-test:line-text))
  (check-equal? '() (diff-mode-test:reported "M-n"))
  (check-equal? 24 (diff-mode-test:point-line))
  (check-equal? '("No next hunk") (diff-mode-test:reported "M-n"))
  (diff-mode-test:go-to-line! 1)
  (check-equal? '("No previous hunk") (diff-mode-test:reported "M-p")))

(test "inside a hunk's header, M-p goes to its start first"
  (diff-mode-test:go-to-line! 13)
  (views:set-point! (diff-mode-test:view) (+ 3 (views:point (diff-mode-test:view))))
  (diff-mode-test:press! "M-p")
  (check-equal? (list 13 0) (list (diff-mode-test:point-line) (- (views:point (diff-mode-test:view)) (diff-mode-test:line-start 13)))))

(test "M-N and M-} go to the next file's --- line, M-P and M-{ back; none: No next file, No previous file"
  (diff-mode-test:go-to-line! 1)
  (diff-mode-test:press! "M-N")
  (check-equal? "--- a/a.txt" (diff-mode-test:line-text))
  (diff-mode-test:press! "M-}")
  (check-equal? "--- a/b.txt" (diff-mode-test:line-text))
  (diff-mode-test:press! "M-{")
  (check-equal? "--- a/a.txt" (diff-mode-test:line-text))
  (diff-mode-test:go-to-line! 20)
  (diff-mode-test:press! "M-P")
  (check-equal? "--- a/b.txt" (diff-mode-test:line-text))
  (diff-mode-test:go-to-line! 1)
  (check-equal? '("No previous file") (diff-mode-test:reported "M-P"))
  (diff-mode-test:go-to-line! 24)
  (check-equal? '("No next file") (diff-mode-test:reported "M-N")))

(test "with diff-mode:read-only? a diff opens read-only, its bare keys move: n, p, TAB, S-TAB, N, P, }, {, and k kills"
  (options:set! diff-mode:read-only? #t)
  (diff-mode-test:write! "ro.diff" two-files)
  (let ([b (diff-mode-test:visit! "ro.diff")])
    (check (buffers:read-only? b))
    (for-each
      (lambda (key expected)
        (diff-mode-test:press! key)
        (check-equal? (list key expected) (list key (diff-mode-test:line-text))))
      '("n" "TAB" "S-TAB" "TAB" "p" "N" "{" "}" "P")
      '("@@ -1,3 +1,3 @@" "@@ -10,2 +10,3 @@ section" "@@ -1,3 +1,3 @@" "@@ -10,2 +10,3 @@ section" "@@ -1,3 +1,3 @@"
        "--- a/b.txt" "--- a/a.txt" "--- a/b.txt" "--- a/a.txt"))
    (diff-mode-test:go-to-line! 21)
    (diff-mode-test:press! "k")
    (check-equal? (substring two-files 0 (- (string-length two-files) 103)) (diff-mode-test:text))
    (buffers:set-read-only! b #f)
    (check (not (buffers:with-buffer b (diff-mode:read-only-mode))))
    (buffers:kill! b))
  (options:unset! diff-mode:read-only?))

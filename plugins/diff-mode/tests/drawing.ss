(import (tuna) (test) (test-user) (buffers) (document) (views) (layout) (keys) (kill-ring) (outline) (diff-mode) (diff-mode-test))

(define text
  (string-append
    "Subject: change\n"
    "diff --git a/a.txt b/a.txt\nindex 1111111..2222222 100644\n--- a/a.txt\n+++ b/a.txt\n"
    "@@ -1,3 +1,3 @@ fn\n one\n-two\n+TWO\n three\n"
    "@@ -10,2 +10,1 @@\n ten\n-eleven\n\\ No newline at end of file\n"
    "diff --git a/b.txt b/b.txt\n--- a/b.txt\n+++ b/b.txt\n"
    "@@ -1 +1 @@\n-bee\n+BEE\n"))

(diff-mode-test:write! "d.diff" text)

(define b (diff-mode-test:visit! "d.diff"))

(define (line-faces line)
  (let* ([doc (buffers:document b)] [start (document:line-start doc line)]
         [end (let ([n (document:length doc)]) (if (< line (document:line doc (- n 1))) (- (document:line-start doc (+ line 1)) 1) (- n 1)))]
         [faces (fold-right
                  (lambda (layer acc)
                    (fold-right
                      (lambda (span acc)
                        (let ([face (and (list? (caddr span)) (assq 'face (caddr span)))])
                          (if (and face (< (max start (car span)) (min end (cadr span)))) (cons (cons (car span) (cdr face)) acc) acc)))
                      acc (buffers:spans layer start end)))
                  '() (buffers:layers b))])
    (let loop ([fs (map cdr (list-sort (lambda (x y) (< (car x) (car y))) faces))] [acc '()])
      (cond [(null? fs) (reverse acc)] [(member (car fs) acc) (loop (cdr fs) acc)] [else (loop (cdr fs) (cons (car fs) acc))]))))

(test "lines take faces by kind: added and removed the shared diff faces, headers, hunk headers and their function, context, no-newline"
  (check-equal?
    '(("diff-mode.header") ("diff-mode.file-header") ("diff-mode.file-header") ("diff-mode.file-header") ("diff-mode.file-header")
      ("diff-mode.hunk-header" "diff-mode.function") ("diff-mode.context") (diff.minus) (diff.plus) ("diff-mode.context")
      ("diff-mode.hunk-header") ("diff-mode.context") (diff.minus) ("diff-mode.no-newline")
      ("diff-mode.file-header") ("diff-mode.file-header") ("diff-mode.file-header") ("diff-mode.hunk-header") (diff.minus) (diff.plus))
    (map (lambda (i) (line-faces (+ i 1))) (iota 20))))

(test "the batch's edits repaint their hunks once it ends: a context line made a removed one takes diff.minus"
  (diff-mode-test:go-to-line! 7)
  (buffers:replace! b (views:point (diff-mode-test:view)) (+ 1 (views:point (diff-mode-test:view))) "-")
  (diff-mode-test:go-to-line! 12)
  (buffers:replace! b (views:point (diff-mode-test:view)) (+ 1 (views:point (diff-mode-test:view))) "+")
  (test-user:settle)
  (check-equal? '((diff.minus) (diff.plus) ("diff-mode.file-header")) (list (line-faces 7) (line-faces 12) (line-faces 2)))
  (buffers:replace! b (views:point (diff-mode-test:view)) (+ 1 (views:point (diff-mode-test:view))) " ")
  (diff-mode-test:go-to-line! 7)
  (buffers:replace! b (views:point (diff-mode-test:view)) (+ 1 (views:point (diff-mode-test:view))) " ")
  (test-user:settle)
  (check-equal? '(("diff-mode.context") ("diff-mode.context")) (list (line-faces 7) (line-faces 12))))

(test "an edit of the first line repaints it, and the text before it stays the buffer's"
  (diff-mode-test:go-to-line! 1)
  (buffers:replace! b (views:point (diff-mode-test:view)) (views:point (diff-mode-test:view)) "diff --git a/z b/z\n")
  (test-user:settle)
  (check-equal? '(("diff-mode.file-header") ("diff-mode.header")) (list (line-faces 1) (line-faces 2)))
  (check-equal? "diff --git a/z b/z\nSubject: change\n" (substring (diff-mode-test:text) 0 35))
  (buffers:replace! b (views:point (diff-mode-test:view)) (+ (views:point (diff-mode-test:view)) 19) "")
  (test-user:settle))

(test "M-k kills the hunk at point onto the kill ring; the file's only hunk takes its headers with it"
  (diff-mode-test:go-to-line! 8)
  (diff-mode-test:press! "M-k")
  (check-equal? "@@ -1,3 +1,3 @@ fn\n one\n-two\n+TWO\n three\n" (kill-ring:text (kill-ring:current)))
  (check-equal? (list 6 "@@ -10,2 +10,1 @@") (list (diff-mode-test:point-line) (diff-mode-test:line-text)))
  (diff-mode-test:press! "M-k")
  (check-equal? "diff --git a/a.txt b/a.txt\nindex 1111111..2222222 100644\n--- a/a.txt\n+++ b/a.txt\n@@ -10,2 +10,1 @@\n ten\n-eleven\n\\ No newline at end of file\n"
                (kill-ring:text (kill-ring:current)))
  (check-equal? "Subject: change\ndiff --git a/b.txt b/b.txt\n--- a/b.txt\n+++ b/b.txt\n@@ -1 +1 @@\n-bee\n+BEE\n" (diff-mode-test:text)))

(test "M-K kills the file's headers and hunks; with none left, No hunks"
  (diff-mode-test:go-to-line! 6)
  (diff-mode-test:press! "M-K")
  (check-equal? "diff --git a/b.txt b/b.txt\n--- a/b.txt\n+++ b/b.txt\n@@ -1 +1 @@\n-bee\n+BEE\n" (kill-ring:text (kill-ring:current)))
  (check-equal? "Subject: change\n" (diff-mode-test:text))
  (check-equal? '("No hunks") (diff-mode-test:reported "M-K"))
  (check-equal? '("No hunks") (diff-mode-test:reported "M-k")))

(test "the outline holds an entry per file, each holding one per hunk named by its header"
  (diff-mode-test:write! "o.diff" text)
  (let* ([o (diff-mode-test:visit! "o.diff")] [roots (outline:roots (outline:get o))])
    (check-equal? '(("b/a.txt" file ("@@ -1,3 +1,3 @@ fn" "@@ -10,2 +10,1 @@")) ("b/b.txt" file ("@@ -1 +1 @@")))
      (map (lambda (e) (list (outline:entry-name e) (outline:entry-kind e) (map outline:entry-name (outline:entry-children e)))) roots))))

(test "Ediff, narrowing, context diffs, change logs, deleting other hunks, follow mode and refining are not bound"
  (for-each
    (lambda (key)
      (check-equal? (list key #f) (list key (views:call-with-view (diff-mode-test:view) (lambda () (keys:lookup (test-user:client) key))))))
    '("C-c C-n" "C-c C-e" "C-c C-u" "C-c C-d" "C-x 4 A" "C-c C-m n" "C-c C-f" "C-c C-b" "C-c C-w" "C-c C-l")))

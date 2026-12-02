(import (tuna) (test) (options) (buffers) (document) (views) (layout) (layout-split) (files) (undo) (diff-mode) (diff-mode-test))

(define before "zero\none\ntwo\nthree\nfour\nfive\nsix\n")

(diff-mode-test:write! "q/a.txt" before)

(define patch "--- a/a.txt\n+++ b/a.txt\n@@ -1,3 +1,3 @@\n one\n-two\n+TWO\n three\n@@ -5,2 +5,2 @@\n five\n-six\n+SIX\n")

(diff-mode-test:write! "q/h.diff" patch)

(define diff (diff-mode-test:visit! "q/h.diff"))

(define (a) (files:buffer-visiting (diff-mode-test:path "q/a.txt")))

(define (back!)
  (let ([v (find (lambda (v) (eq? (views:buffer v) diff)) (layout:views))])
    (if v (layout:select! v) (layout:switch-to-buffer diff))))

(define (reset!)
  (let ([n (document:length (buffers:document (a)))]) (buffers:replace! (a) 1 (- n 1) before)))

(define (said keys) (diff-mode-test:press! keys) (diff-mode-test:take-said!))

(test "C-c C-t says whether the hunk is applied, where, and shows its place; nothing changes"
  (diff-mode-test:go-to-line! 3)
  (check-equal? '("Hunk not yet applied at offset 1 line") (said "C-c C-t"))
  (check-equal? (list before #f) (list (diff-mode-test:text (a)) (buffers:modified? (a))))
  (check (exists (lambda (v) (eq? (views:buffer v) (a))) (layout:views))))

(test "C-c C-a applies the hunk to the file's buffer, unsaved, says where, and moves to the next hunk"
  (back!)
  (diff-mode-test:go-to-line! 3)
  (check-equal? '("Hunk applied at offset 1 line") (said "C-c C-a"))
  (check-equal? (list "zero\none\nTWO\nthree\nfour\nfive\nsix\n" #t before "@@ -5,2 +5,2 @@")
                (list (diff-mode-test:text (a)) (buffers:modified? (a)) (diff-mode-test:read "q/a.txt") (diff-mode-test:line-text)))
  (diff-mode-test:go-to-line! 3)
  (check-equal? '("Hunk already applied at offset 1 line") (said "C-c C-t")))

(test "the application is one edit: one undo takes it back"
  (let ([v (layout:display-buffer (a))])
    (layout:select! v)
    (diff-mode-test:press! "C-/")
    (check-equal? before (diff-mode-test:text (a)))
    (diff-mode-test:press! "C-?")
    (diff-mode-test:take-said!)
    (back!)))

(test "on an applied hunk, C-c C-a asks to undo it: n does nothing, y undoes it"
  (diff-mode-test:go-to-line! 3)
  (diff-mode-test:answer! #f)
  (check-equal? '("(Nothing done)") (said "C-c C-a"))
  (check-equal? (list '("Hunk has already been applied; undo it? ") "zero\none\nTWO\nthree\nfour\nfive\nsix\n")
                (list (diff-mode-test:take-asked!) (diff-mode-test:text (a))))
  (back!)
  (diff-mode-test:go-to-line! 3)
  (diff-mode-test:answer! #t)
  (check-equal? '("Hunk undone at offset 1 line") (said "C-c C-a"))
  (check-equal? (list '("Hunk has already been applied; undo it? ") before) (list (diff-mode-test:take-asked!) (diff-mode-test:text (a)))))

(test "C-u C-c C-a on a hunk not yet applied asks to apply it now"
  (back!)
  (diff-mode-test:go-to-line! 3)
  (diff-mode-test:answer! #t)
  (check-equal? '("Hunk applied at offset 1 line") (said "C-u C-c C-a"))
  (check-equal? '("Hunk hasn't been applied yet; apply it now? ") (diff-mode-test:take-asked!))
  (check-equal? "zero\none\nTWO\nthree\nfour\nfive\nsix\n" (diff-mode-test:text (a)))
  (reset!))

(test "with diff-mode:advance-after-apply? #f, point stays on the hunk"
  (back!)
  (options:set! diff-mode:advance-after-apply? #f)
  (diff-mode-test:go-to-line! 8)
  (diff-mode-test:press! "C-c C-a")
  (check-equal? (list 8 "zero\none\ntwo\nthree\nfour\nfive\nSIX\n") (list (diff-mode-test:point-line) (diff-mode-test:text (a))))
  (options:unset! diff-mode:advance-after-apply?)
  (diff-mode-test:take-said!)
  (reset!))

(test "a hunk whose text the file does not hold: C-c C-a says Can't find the text to patch, C-c C-t Hunk text not found"
  (diff-mode-test:write! "q/n.diff" "--- a/a.txt\n+++ b/a.txt\n@@ -1,1 +1,1 @@\n-nothere\n+QQQ\n")
  (diff-mode-test:visit! "q/n.diff")
  (diff-mode-test:go-to-line! 3)
  (check-equal? '("Can't find the text to patch") (diff-mode-test:reported "C-c C-a"))
  (check-equal? '("Hunk text not found") (said "C-c C-t")))

(test "a backup file asks Really apply this hunk; no refuses"
  (diff-mode-test:write! "q/c.txt~" "one\ntwo\n")
  (diff-mode-test:write! "q/b.diff" "--- c.txt~\n+++ c.txt~\n@@ -1,2 +1,2 @@\n one\n-two\n+TWO\n")
  (diff-mode-test:visit! "q/b.diff")
  (diff-mode-test:go-to-line! 3)
  (diff-mode-test:answer! #f)
  (check-equal? '("Use C-u C-c C-a to apply it to the other file") (diff-mode-test:reported "C-c C-a"))
  (check-equal? '("Really apply this hunk to c.txt~? ") (diff-mode-test:take-asked!)))

(test "a hunk deleting its whole file asks Delete file; y deletes it and kills its buffer"
  (diff-mode-test:write! "q/gone.txt" "x\ny\n")
  (diff-mode-test:write! "q/g.diff" "--- a/gone.txt\n+++ /dev/null\n@@ -1,2 +0,0 @@\n-x\n-y\n")
  (diff-mode-test:visit! "q/g.diff")
  (diff-mode-test:go-to-line! 3)
  (diff-mode-test:answer! #t)
  (diff-mode-test:press! "C-c C-a")
  (check-equal? (list '("Delete file ~/q/gone.txt? ") #f #f)
                (list (diff-mode-test:take-asked!) (file-exists? (diff-mode-test:path "q/gone.txt"))
                      (files:buffer-visiting (diff-mode-test:path "q/gone.txt")))))

(test "with the region, C-c C-a applies every hunk it overlaps, unsaved"
  (back!)
  (diff-mode-test:go-to-line! 4)
  (views:set-mark! (diff-mode-test:view) (views:point (diff-mode-test:view)))
  (diff-mode-test:go-to-line! 10)
  (check-equal? '("Edited 1 buffer") (said "C-c C-a"))
  (check-equal? (list "zero\none\nTWO\nthree\nfour\nfive\nSIX\n" before) (list (diff-mode-test:text (a)) (diff-mode-test:read "q/a.txt")))
  (views:set-mark! (diff-mode-test:view) #f)
  (reset!))

(test "C-c C-m a applies every hunk and saves; one failing changes nothing"
  (back!)
  (check-equal? '("Wrote ~/q/a.txt" "Saved 1 buffer") (said "C-c C-m a"))
  (check-equal? "zero\none\nTWO\nthree\nfour\nfive\nSIX\n" (diff-mode-test:read "q/a.txt"))
  (check-equal? '("2 hunks failed; no buffers changed") (said "C-c C-m a"))
  (check-equal? '("Wrote ~/q/a.txt" "Saved 1 buffer") (said "C-u C-c C-m a"))
  (check-equal? before (diff-mode-test:read "q/a.txt")))

(test "C-c M-u asks, reverse-applies the hunk, saves its file and kills the hunk"
  (diff-mode-test:press! "C-c C-m a")
  (diff-mode-test:take-said!)
  (back!)
  (diff-mode-test:go-to-line! 8)
  (diff-mode-test:answer! #t)
  (diff-mode-test:press! "C-c M-u")
  (check-equal? '("Really reverse-apply and kill hunk(s)? ") (diff-mode-test:take-asked!))
  (check-equal? (list "zero\none\nTWO\nthree\nfour\nfive\nsix\n" "--- a/a.txt\n+++ b/a.txt\n@@ -1,3 +1,3 @@\n one\n-two\n+TWO\n three\n")
                (list (diff-mode-test:read "q/a.txt") (diff-mode-test:text diff)))
  (options:set! diff-mode:confirm-revert-and-kill? #f)
  (diff-mode-test:go-to-line! 3)
  (diff-mode-test:press! "C-c M-u")
  (check-equal? (list '() before "") (list (diff-mode-test:take-asked!) (diff-mode-test:read "q/a.txt") (diff-mode-test:text diff)))
  (options:unset! diff-mode:confirm-revert-and-kill?))

(test "a hunk's text found both before and after its line applies at the nearer, as Emacs's searches find them"
  (diff-mode-test:write! "q/near.txt" "zzb\nc\nxb\nc\n")
  (diff-mode-test:write! "q/near.diff" "--- a/near.txt\n+++ b/near.txt\n@@ -2,2 +2,2 @@\n-b\n-c\n+B\n+C\n")
  (diff-mode-test:visit! "q/near.diff")
  (diff-mode-test:take-said!)
  (diff-mode-test:go-to-line! 3)
  (check-equal? '("Hunk applied at offset 1 line") (said "C-c C-a"))
  (check-equal? "zzB\nC\nxb\nc\n" (diff-mode-test:text (files:buffer-visiting (diff-mode-test:path "q/near.txt")))))

(test "C-c C-m a applies each file's hunks to that file, crossing from one file to the next"
  (diff-mode-test:write! "m/x.txt" "x1\nx2\nx3\n")
  (diff-mode-test:write! "m/y.txt" "y1\ny2\ny3\n")
  (diff-mode-test:write! "m/m.diff"
    (string-append "--- a/x.txt\n+++ b/x.txt\n@@ -1,2 +1,2 @@\n x1\n-x2\n+X2\n"
                   "--- a/y.txt\n+++ b/y.txt\n@@ -2,2 +2,2 @@\n y2\n-y3\n+Y3\n"))
  (diff-mode-test:visit! "m/m.diff")
  (diff-mode-test:take-said!)
  (check-equal? '("Wrote ~/m/x.txt" "Wrote ~/m/y.txt" "Saved 2 buffers") (said "C-c C-m a"))
  (check-equal? '("x1\nX2\nx3\n" "y1\ny2\nY3\n") (list (diff-mode-test:read "m/x.txt") (diff-mode-test:read "m/y.txt"))))

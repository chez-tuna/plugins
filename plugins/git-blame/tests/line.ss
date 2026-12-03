(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (options) (editing) (undo)
        (git) (git-mode) (git-file) (git-blame) (git-status-test) (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(define lib (git-file-test:visit! "repo" "lib.py"))

(options:set! git-blame:line-mode #t)

(define (line-blames)
  (git-status-test:settle!)
  (test-user:settle)
  (map test-user:element-text (test-user:elements (git-status-test:drawn) "git-blame-line")))

;; The blame of a line shows once the line diff has run for the text as it is.
(define (line-blame-at! line)
  (git-file-test:go-to-line! line)
  (git-status-test:press! "C-e")
  (let ([shown '()])
    (test-runner:wait-until (lambda () (set! shown (line-blames)) (pair? shown)))
    (car shown)))

(define (ends-with? s tail)
  (and (>= (string-length s) (string-length tail)) (string=? tail (substring s (- (string-length s) (string-length tail)) (string-length s)))))

(test "git-blame:line-mode shows the current line's blame after its end: author, age and summary"
  (let ([text (line-blame-at! 2)])
    (check (string=? "Bob, " (substring text 0 5)))
    (check (ends-with? text " ago • Bob edits line 3"))))

(test "a changed line, and a staged one, say Not Committed Yet; only the current line shows"
  (check-equal? "Not Committed Yet" (line-blame-at! 1))
  (check-equal? "Not Committed Yet" (line-blame-at! 3))
  (check-equal? 1 (length (line-blames))))

(test "typing on a line makes it Not Committed Yet once the line diff returns"
  (line-blame-at! 4)
  (test-user:type! "x")
  (test-runner:wait-until (lambda () (equal? '("Not Committed Yet") (line-blames))))
  (git-status-test:press! "C-/"))

(test "after a git command, the committed text is blamed again: a line committed then names its commit"
  (git-mode:run repo '("commit" "-qam" "Commit everything"))
  (git-status-test:settle!)
  (test-runner:wait-until (lambda () (let ([b (line-blame-at! 1)]) (ends-with? b "• Commit everything")))))

(test "another view shows no line blame; nor does a blamed buffer"
  (check-equal? 1 (length (line-blames)))
  (git-file-test:menu! "b")
  (check-equal? '() (line-blames))
  (git-status-test:press! "q"))

(test "a file git does not track and a blob show no line blame"
  (git-file-test:visit! "repo" "new.txt")
  (git-status-test:press! "C-e")
  (check-equal? '() (line-blames))
  (layout:switch-to-buffer lib)
  (git-file-test:menu! "p")
  (check-equal? '() (line-blames)))

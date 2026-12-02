(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (modes) (options) (editing)
        (undo) (kill-ring) (commands) (git) (git-mode) (git-diff) (git-file) (git-blame) (python) (transient-test) (git-status-test)
        (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(define lib (git-file-test:visit! "repo" "lib.py"))

(define (s r) (git-file-test:short "repo" r))

(define (headings)
  (test-user:settle)
  (map test-user:element-text (test-user:elements (git-status-test:drawn) "git-blame-heading")))

(define (heading-summaries) (map (lambda (h) (if (string=? h "Not Yet Committed") h (substring h 38 (string-length h)))) (headings)))

(define (heading-authors) (map (lambda (h) (if (string=? h "Not Yet Committed") h (substring h 0 21))) (headings)))

(define (messages-during keys)
  (map condition-message (test-runner:reports-during (lambda () (git-file-test:press! keys)))))

(define (menu-messages-during key)
  (map condition-message (test-runner:reports-during (lambda () (git-file-test:menu! key)))))

(test "C-c M-g b blames the buffer's text: a heading above each run of lines from one commit, uncommitted lines Not Yet Committed; read-only while blaming"
  (git-status-test:take-said!)
  (git-file-test:menu! "b")
  (check-equal? '("Blaming..." "Blaming...done") (git-status-test:take-said!))
  (check-equal? '("Not Yet Committed" "Bob edits line 3" "Not Yet Committed" "Bob edits line 5" "Add old.py" "Not Yet Committed" "Bob edits line 3")
                (heading-summaries))
  (check-equal? "Bob                  " (cadr (heading-authors)))
  (check (buffers:read-only? lib))
  (check (git-blame:blaming? lib))
  (check (member "Blame" (map test-user:element-text (test-user:elements (test-user:screen) "status-line-segment")))))

(test "a heading's date is the committer's, YYYY-MM-DD HH:MM in local time"
  (let ([h (cadr (headings))])
    (check (char=? #\- (string-ref h 25)))
    (check (char=? #\: (string-ref h 34)))))

(test "n and p move between chunks; No more chunks past the last and before the first"
  (git-file-test:go-to-line! 1)
  (git-file-test:press! "n")
  (check-equal? 2 (git-file-test:point-line))
  (git-file-test:press! "n n n n n")
  (check-equal? 7 (git-file-test:point-line))
  (check-equal? '("No more chunks") (messages-during "n"))
  (git-file-test:press! "p")
  (check-equal? 6 (git-file-test:point-line))
  (git-file-test:go-to-line! 1)
  (check-equal? '("No more chunks") (messages-during "p")))

(test "N and P move to the next and previous chunk of the same commit"
  (git-file-test:go-to-line! 2)
  (git-file-test:press! "N")
  (check-equal? 7 (git-file-test:point-line))
  (check-equal? '("No more chunks from same commit") (messages-during "N"))
  (git-file-test:press! "P")
  (check-equal? 2 (git-file-test:point-line)))

(test "RET shows the chunk's commit, selected; on an uncommitted line, This line has not been committed yet"
  (git-file-test:go-to-line! 2)
  (git-file-test:press! "RET")
  (check-equal? "*git-revision: repo*" (git-file-test:shown))
  (layout:switch-to-buffer lib)
  (git-file-test:go-to-line! 1)
  (check-equal? '("This line has not been committed yet") (messages-during "RET")))

(test "M-w puts the chunk's full hash on the kill ring and echoes it"
  (git-file-test:go-to-line! 2)
  (git-status-test:take-said!)
  (git-file-test:press! "M-w")
  (let ([hash (git-status-test:git-out "repo" "rev-parse" "HEAD~3")])
    (check-equal? (list (substring hash 0 40)) (git-status-test:take-said!))))

(test "c cycles the styles: headings, a highlighted first line, rules, a margin column, headings again"
  (git-file-test:press! "c")
  (check-equal? '() (headings))
  (check (pair? (filter (lambda (e) (equal? "git-blame.highlight" (test-user:element-attribute e "data-face")))
                        (test-user:elements-with (test-user:screen) "data-face"))))
  (git-file-test:press! "c")
  (check-equal? 7 (length (test-user:elements (git-status-test:drawn) "git-blame-separator")))
  (git-file-test:press! "c")
  (check (exists (lambda (c) (equal? "Bob edits line 3" (test-user:element-text c)))
                 (filter (lambda (c) (equal? "git-blame" (test-user:element-attribute c "data-gutter")))
                         (test-user:elements (test-user:screen) "view-gutter-cell"))))
  (git-file-test:press! "c")
  (check-equal? 7 (length (headings))))

(test "a printing key while blaming read-only says the buffer is read-only; C-x C-q makes it editable, the keys off, and back"
  (check-equal? '("lib.py is read-only") (messages-during "a"))
  (git-file-test:press! "C-x C-q")
  (check (not (git-blame:read-only-mode? lib)))
  (git-file-test:go-to-line! 2)
  (git-file-test:press! "n")
  (check-equal? "L1 work\nnL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\n" (git-file-test:text))
  (git-file-test:press! "C-/")
  (git-file-test:press! "C-x C-q")
  (check (git-blame:read-only-mode? lib)))

(test "b on an uncommitted line blames HEAD's version of the file, in the same style, recursively; b again follows a line across the rename; q kills each"
  (git-file-test:go-to-line! 1)
  (git-file-test:press! "b")
  (check-equal? (string-append "lib.py.~" (s "HEAD") "~") (git-file-test:shown))
  (check (git-blame:blaming? (views:buffer (git-file-test:view))))
  (git-file-test:go-to-line! 2)
  (git-file-test:press! "b")
  (check-equal? (string-append "old.py.~" (s "HEAD~4") "~") (git-file-test:shown))
  (check-equal? 3 (git-file-test:point-line))
  (let ([old (views:buffer (git-file-test:view))])
    (git-file-test:go-to-line! 1)
    (check-equal? '("Chunk has no further history") (messages-during "b"))
    (git-file-test:press! "q")
    (check (not (buffers:live? old))))
  (check-equal? (string-append "lib.py.~" (s "HEAD") "~") (git-file-test:shown))
  (git-file-test:press! "q")
  (check-equal? "lib.py" (git-file-test:shown)))

(test "r and f in a file buffer say Only blob buffers can be blamed in reverse"
  (check-equal? '("Only blob buffers can be blamed in reverse") (messages-during "r")))

(test "q in the file buffer stops blaming and gives read-only back as it was"
  (git-file-test:press! "q")
  (check (not (git-blame:blaming? lib)))
  (check (not (buffers:read-only? lib))))

(test "an edit while blaming moves the headings with their lines; a save blames again, the edited line not yet committed"
  (git-file-test:menu! "m")
  (check (not (buffers:read-only? lib)))
  (git-file-test:go-to-line! 5)
  (test-user:type! "x")
  (git-status-test:take-said!)
  (files:save-buffer lib)
  (test-runner:wait-until (lambda () (member "Blaming...done" (git-status-test:take-said!))))
  (test-user:settle)
  (check-equal? 6 (length (test-user:elements (git-status-test:drawn) "git-blame-separator"))))

(test "C-c C-q quits a blame that is not read-only"
  (git-file-test:press! "C-c C-q")
  (check (not (git-blame:blaming? lib))))

(test "b on a file git does not track says Buffer isn't visiting a tracked file; m in a blob, Blob buffers aren't supported"
  (git-file-test:visit! "repo" "new.txt")
  (check-equal? '("Buffer isn't visiting a tracked file") (menu-messages-during "b"))
  (layout:switch-to-buffer lib)
  (git-file-test:menu! "p")
  (check-equal? '("Blob buffers aren't supported")
                (map condition-message (test-runner:reports-during (lambda () (views:call-with-view (git-file-test:view) (lambda () (commands:run git-blame:echo)))))))
  (layout:switch-to-buffer lib))

(test "r in a commit's blob blames the commits that removed each line; f, the last commits each line is in"
  (let ([blob (git-file:visit-blob repo "HEAD~1" "lib.py")])
    (layout:switch-to-buffer blob)
    (let ([r (test-runner:reports-during (lambda () (git-file-test:press! "r")))])
      (check-equal? '() (map condition-message r)))
    (check (member "Ada drops line 2" (heading-summaries)))
    (git-file-test:press! "q")
    (let ([r (test-runner:reports-during (lambda () (git-file-test:press! "f")))])
      (check-equal? '() (map condition-message r)))
    (check (pair? (headings)))
    (git-file-test:press! "q")
    (layout:switch-to-buffer lib)))

(test "the blame menu: arguments with -w in, and the actions that apply here"
  (git-file-test:menu! "B")
  (check-equal? '("Blame" ("Arguments" ("- w" "Ignore whitespace" "*-w") ("- r" "Do not treat root commits as boundaries" "--root")
                           ("- P" "Follow only first parent" "--first-parent")
                           ("- M" "Detect lines moved or copied within a file" "-M") ("- C" "Detect lines moved or copied between files" "-C"))
                  ("Actions" ("b" "Show commits adding lines") ("m" "Blame echo")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

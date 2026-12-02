(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (options) (editing) (undo)
        (commands) (git) (git-mode) (git-diff) (git-log) (git-file) (git-blame) (python) (transient-test) (git-status-test)
        (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(define lib (git-file-test:visit! "repo" "lib.py"))

(options:set! git-log:preview-delay 0)

(define (headings)
  (test-user:settle)
  (map test-user:element-text (test-user:elements (git-status-test:drawn) "git-blame-heading")))

(define (heading-summaries) (map (lambda (h) (if (string=? h "Not Yet Committed") h (substring h 38 (string-length h)))) (headings)))

(define (messages-during keys)
  (map condition-message (test-runner:reports-during (lambda () (git-file-test:press! keys)))))

(define (said-done?) (member "Blaming...done" (git-status-test:take-said!)))

(define (blame!)
  (git-status-test:take-said!)
  (git-file-test:menu! "b")
  (check (git-blame:blaming? (views:buffer (git-file-test:view)))))

(define (quit!) (git-file-test:press! "q"))

(define (shown-names) (map (lambda (v) (buffers:name (views:buffer v))) (layout:views)))

(define (commit-shown-text)
  (let ([b (buffers:find "*git-revision: repo*")]) (and b (document:text (buffers:document b)))))

(define (contains? s part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length s))
         (or (string=? part (substring s i (+ i (string-length part)))) (loop (+ i 1))))))

;; A blame held in git until the test lets it go, so the buffer is blamed
;; with no chunk yet.
(define held '())

(define holding? #f)

(define (hold-blames next . arguments)
  (when holding? (suspend (lambda (resume) (set! held (cons resume held)))))
  (apply next arguments))

(define (release!)
  (set! holding? #f)
  (for-each (lambda (resume) (resume void)) held)
  (set! held '()))

(advice-add! git:blame hold-blames)

(test "p from inside a chunk goes to that chunk's start, as Magit's previous-single-char-property-change"
  (blame!)
  (git-file-test:go-to-line! 7)
  (views:set-point! (git-file-test:view) (+ (views:point (git-file-test:view)) 1))
  (git-file-test:press! "p")
  (check-equal? 7 (git-file-test:point-line))
  (check-equal? (document:line-start (buffers:document lib) 7) (views:point (git-file-test:view)))
  (git-file-test:press! "p")
  (check-equal? 6 (git-file-test:point-line)))

(test "M-w on an uncommitted chunk says the line is not committed, where Magit copies the zero hash"
  (git-file-test:go-to-line! 1)
  (check-equal? '("This line has not been committed yet") (messages-during "M-w")))

(test "SPC shows the chunk's commit without selecting it; SPC again and DEL scroll it, the file staying selected"
  (git-file-test:go-to-line! 2)
  (git-file-test:press! "SPC")
  (check-equal? "lib.py" (git-file-test:shown))
  (check (member "*git-revision: repo*" (shown-names)))
  (check (contains? (commit-shown-text) "Bob edits line 3"))
  (check-equal? '() (messages-during "SPC"))
  (check-equal? '() (messages-during "DEL"))
  (check-equal? '() (messages-during "S-SPC"))
  (check-equal? "lib.py" (git-file-test:shown))
  (git-file-test:go-to-line! 1)
  (check-equal? '("This line has not been committed yet") (messages-during "SPC")))

(test "entering another chunk with the commit buffer shown shows that chunk's commit there"
  (git-file-test:go-to-line! 2)
  (git-file-test:press! "n n")
  (check-equal? 4 (git-file-test:point-line))
  (test-runner:wait-until (lambda () (contains? (commit-shown-text) "Bob edits line 5")))
  (check-equal? "lib.py" (git-file-test:shown)))

(test "under the lines style, entering a chunk echoes its summary"
  (git-file-test:press! "c c")
  (git-file-test:go-to-line! 1)
  (git-status-test:take-said!)
  (git-file-test:press! "n")
  (check (member "Bob edits line 3" (git-status-test:take-said!)))
  (git-file-test:press! "c c"))

(test "a click on a heading puts point on its chunk's first line"
  (git-file-test:go-to-line! 1)
  (let ([heading (list-ref (test-user:elements (git-status-test:drawn) "git-blame-heading") 3)])
    (test-user:click-element! heading)
    (check-equal? 4 (git-file-test:point-line))))

(test "the menu while blaming read-only: b, m and q, and Cycle style"
  (git-file-test:press! "B")
  (check-equal? '(("Actions" ("b" "Show commits adding lines") ("m" "Blame echo") ("q" "Quit blaming"))
                  ("Refresh" ("c" "Cycle style")))
                (cddr (transient-test:menu)))
  (git-status-test:press! "C-g"))

(test "a click on a margin cell puts point on that line"
  (git-file-test:press! "c c c")
  (let ([cells (filter (lambda (c) (equal? "git-blame" (test-user:element-attribute c "data-gutter")))
                       (test-user:elements (git-status-test:drawn) "view-gutter-cell"))])
    (test-user:click-element! (list-ref cells 4))
    (check-equal? 5 (git-file-test:point-line)))
  (git-file-test:press! "c")
  (quit!))

(test "a revert while blaming blames the text read again"
  (blame!)
  (check (member "Bob edits line 5" (heading-summaries)))
  (call-with-output-file (git-test/repositories:path "repo/lib.py") (lambda (p) (put-string p "L1 ada\nL3 bob\n")) 'replace)
  (git-status-test:take-said!)
  (files:revert-from-file lib)
  (test-runner:wait-until said-done?)
  (check-equal? '("Rename old.py to lib.py" "Bob edits line 3") (heading-summaries))
  (git-file-test:press! "C-c C-q")
  (call-with-output-file (git-test/repositories:path "repo/lib.py") (lambda (p) (put-string p "L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\n")) 'replace)
  (files:revert-from-file lib))

(test "b in a blob of the index blames that blob's own text: its staged line is not yet committed"
  (git-file-test:menu! "p")
  (check-equal? "lib.py.~{index}~" (git-file-test:shown))
  (git-status-test:take-said!)
  (git-file-test:press! "b")
  (check-equal? '("Rename old.py to lib.py" "Bob edits line 3" "Not Yet Committed" "Bob edits line 5" "Add old.py" "Bob edits line 3")
                (heading-summaries))
  (quit!))

(test "the menu in a blob: b, r and f, no m"
  (git-file-test:menu! "B")
  (check-equal? '(("Actions" ("b" "Show commits adding lines") ("r" "Show commits removing lines") ("f" "Show last commits that still have lines")))
                (cddr (transient-test:menu)))
  (git-status-test:press! "C-g")
  (layout:switch-to-buffer lib))

(test "the menu blaming not read-only: q, no m"
  (git-file-test:menu! "m")
  (git-status-test:press! "C-c M-g")
  (git-status-test:press! "B")
  (check (not (member '("m" "Blame echo") (cdr (assoc "Actions" (cddr (transient-test:menu)))))))
  (check (member '("q" "Quit blaming") (cdr (assoc "Actions" (cddr (transient-test:menu))))))
  (git-status-test:press! "C-g")
  (git-file-test:press! "C-c C-q"))

(define blamed-with '())

(define (note-arguments next repository path arguments source)
  (set! blamed-with arguments)
  (next repository path arguments source))

(test "-M reads a positive number, asking again otherwise; a blame from the menu passes -M30"
  (advice-add! git:blame note-arguments)
  (git-file-test:menu! "B")
  (git-status-test:take-said!)
  (git-status-test:answer! "abc" "30")
  (git-status-test:press! "- M")
  (check-equal? '("Please enter a natural number (excluding zero).") (git-status-test:take-said!))
  (git-status-test:press! "b")
  (check (member "-M30" blamed-with))
  (check (member "-w" blamed-with))
  (advice-remove! git:blame note-arguments)
  (quit!))

(test "b while blaming before any chunk has arrived says Still blaming, commit data not available yet"
  (set! holding? #t)
  (git-status-test:press! "C-c M-g")
  (test-user:press! "b")
  (test-runner:wait-until (lambda () (pair? held)))
  (check-equal? '("Still blaming, commit data not available yet")
                (map condition-message (test-runner:reports-during (lambda () (test-user:press! "b") (test-user:settle) (test-user:settle)))))
  (release!)
  (git-status-test:settle!)
  (quit!))

(test "a buffer killed while git blames it is left alone: no error and no Blaming...done"
  (let ([other (git-file-test:visit! "repo" "other.txt")])
    (set! holding? #t)
    (git-status-test:take-said!)
    (git-status-test:press! "C-c M-g")
    (test-user:press! "b")
    (test-runner:wait-until (lambda () (pair? held)))
    (buffers:kill! other)
    (check-equal? '() (map condition-message (test-runner:reports-during (lambda () (release!) (git-status-test:settle!)))))
    (check (not (member "Blaming...done" (git-status-test:take-said!))))
    (layout:switch-to-buffer lib)))

(test "git failing turns blaming off with Blaming...failed, and read-only back as it was"
  (options:set! git-blame:arguments '("--no-such-option"))
  (git-status-test:take-said!)
  (git-file-test:menu! "b")
  (check (member "Blaming...failed" (git-status-test:take-said!)))
  (check (not (git-blame:blaming? lib)))
  (check (not (buffers:read-only? lib)))
  (options:unset! git-blame:arguments))

(test "a line's blame on a long line stands after its last row"
  (options:set! git-blame:line-mode #t)
  (git-file-test:go-to-line! 2)
  (git-status-test:press! "C-e")
  (test-user:type! (make-string 700 #\y))
  (test-runner:wait-until (lambda () (pair? (test-user:elements (git-status-test:drawn) "git-blame-line"))))
  (let* ([lines (filter (lambda (l) (pair? (test-user:elements l "git-blame-line"))) (test-user:elements (git-status-test:drawn) "line"))]
         [line (car (last-pair lines))])
    (check-equal? "1" (test-user:element-attribute line "data-segment"))
    (check (contains? (test-user:element-text line) (string-append "yyyyNot Committed Yet")))))

(test "git-blame:line-text, changed, gives the text drawn"
  (let ([custom (lambda (next chunk commit) "custom text")])
    (advice-add! git-blame:line-text custom)
    (git-status-test:press! "C-a")
    (test-runner:wait-until (lambda () (equal? '("custom text") (map test-user:element-text (test-user:elements (git-status-test:drawn) "git-blame-line")))))
    (advice-remove! git-blame:line-text custom))
  (git-status-test:press! "C-/")
  (options:unset! git-blame:line-mode))

(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (modes) (options) (ask)
        (editing) (commands) (git) (git-mode) (git-file) (python) (git-status-test) (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(define lib (git-file-test:visit! "repo" "lib.py"))

(define (s r) (git-file-test:short "repo" r))

(define (menu-messages-during key)
  (map condition-message (test-runner:reports-during (lambda () (git-file-test:menu! key)))))

(define (messages-during keys)
  (map condition-message (test-runner:reports-during (lambda () (git-file-test:press! keys)))))

(test "C-c M-g p from line 5 shows the index's version, at the line that corresponds, read-only, in the file's mode"
  (git-file-test:go-to-line! 4)
  (git-file-test:menu! "p")
  (check-equal? "lib.py.~{index}~" (git-file-test:shown))
  (check-equal? "L1 ada\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8\n" (git-file-test:text))
  (check-equal? 4 (git-file-test:point-line))
  (let ([b (views:buffer (git-file-test:view))])
    (check (buffers:read-only? b))
    (check (modes:derived? (modes:major-mode b) python:mode))
    (check-equal? '("{index}" "lib.py") (buffers:with-buffer b (list (git-file:revision) (git-file:path))))
    (check (buffers:with-buffer b (git-file:blob-mode)))))

(test "p steps from the index to HEAD's version, then to each older commit that changed the file, saying its summary and age"
  (git-status-test:take-said!)
  (git-file-test:press! "p")
  (check-equal? (string-append "lib.py.~" (s "HEAD") "~") (git-file-test:shown))
  (check (let ([said (git-status-test:take-said!)]) (and (pair? said) (string=? "Ada drops line 2 (" (substring (car said) 0 18)))))
  (git-file-test:press! "p")
  (check-equal? (string-append "lib.py.~" (s "HEAD~1") "~") (git-file-test:shown))
  (git-file-test:press! "p")
  (git-file-test:press! "p")
  (check-equal? (string-append "old.py.~" (s "HEAD~3") "~") (git-file-test:shown))
  (git-file-test:press! "p")
  (check-equal? (string-append "old.py.~" (s "HEAD~4") "~") (git-file-test:shown))
  (check-equal? '("You have reached the beginning of time") (messages-during "p")))

(test "n steps forward, through HEAD's version and the index's, to the working tree's file; there, You have reached the end of time"
  (git-file-test:press! "n")
  (check-equal? (string-append "old.py.~" (s "HEAD~3") "~") (git-file-test:shown))
  (git-file-test:press! "n")
  (git-file-test:press! "n")
  (git-file-test:press! "n")
  (check-equal? (string-append "lib.py.~" (s "HEAD") "~") (git-file-test:shown))
  (git-file-test:press! "n")
  (check-equal? "lib.py.~{index}~" (git-file-test:shown))
  (git-file-test:press! "n")
  (check-equal? "lib.py" (git-file-test:shown))
  (check-equal? '("You have reached the end of time") (menu-messages-during "n")))

(test "p typed again before the first has shown its version shows one buffer of that version"
  (layout:switch-to-buffer lib)
  (for-each buffers:kill! (filter (lambda (b) (buffers:with-buffer b (git-file:revision))) (buffers:all)))
  (git-file-test:menu! "p")
  (let ([before (length (buffers:all))])
    (test-user:press-together! "p p")
    (git-status-test:settle!)
    (test-runner:wait-until (lambda () (not (equal? "lib.py.~{index}~" (git-file-test:shown)))))
    (git-status-test:settle!)
    (check-equal? (+ before 1) (length (buffers:all))))
  (layout:switch-to-buffer lib))

(test "visiting a version again reuses its buffer"
  (let ([before (length (buffers:all))])
    (git-file-test:menu! "p")
    (check-equal? before (length (buffers:all)))))

(test "C-x C-q in a blob makes it editable and its single keys off; again, read-only and on"
  (git-file-test:press! "C-x C-q")
  (check (not (buffers:read-only? (views:buffer (git-file-test:view)))))
  (git-file-test:press! "p")
  (check-equal? "lib.py.~{index}~" (git-file-test:shown))
  (git-file-test:press! "C-/")
  (git-file-test:press! "C-x C-q")
  (check (buffers:read-only? (views:buffer (git-file-test:view)))))

(test "a blob visits no file and offers none: C-x C-s says (No changes need to be saved)"
  (git-status-test:take-said!)
  (git-file-test:press! "C-x C-s")
  (check-equal? '("(No changes need to be saved)") (git-status-test:take-said!)))

(test "V in a blob shows the working tree's file; elsewhere, Not visiting a blob"
  (git-file-test:menu! "V")
  (check-equal? "lib.py" (git-file-test:shown))
  (check-equal? '("Not visiting a blob") (menu-messages-during "V")))

(test "q in a blob shown in one view kills it"
  (git-file-test:menu! "p")
  (let ([b (views:buffer (git-file-test:view))])
    (git-file-test:press! "q")
    (check (not (buffers:live? b)))))

(test "p in a file git does not track says Buffer isn't visiting a tracked file"
  (git-file-test:visit! "repo" "new.txt")
  (check-equal? '("Buffer isn't visiting a tracked file") (menu-messages-during "p"))
  (layout:switch-to-buffer lib))

(test "v asks for a revision, the current branch by default, then a file of it, and shows that version"
  (git-status-test:take-asked!)
  (git-status-test:answer! "HEAD~4" "old.py")
  (git-file-test:menu! "v")
  (check-equal? '("Find file from revision (default main): " "Find file: ") (git-status-test:take-asked!))
  (check-equal? (string-append "old.py.~" (s "HEAD~4") "~") (git-file-test:shown))
  (check-equal? "L1\nL2\nL3\nL4\nL5\nL6\n" (git-file-test:text))
  (layout:switch-to-buffer lib))

(test "git-file:update-index in an {index} blob made editable asks, then writes its text as the file's index entry"
  (layout:switch-to-buffer lib)
  (git-file-test:menu! "p")
  (check-equal? "lib.py.~{index}~" (git-file-test:shown))
  (git-file-test:press! "C-x C-q")
  (git-file-test:go-to-line! 1)
  (test-user:type! "index ")
  (git-status-test:take-asked!)
  (git-status-test:answer! #t)
  (views:call-with-view (git-file-test:view) (lambda () (commands:run git-file:update-index)))
  (git-status-test:settle!)
  (check-equal? '("Update index with contents of lib.py.~{index}~?") (git-status-test:take-asked!))
  (check-equal? "index L1 ada\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8\n" (git-status-test:git-out "repo" "show" ":lib.py"))
  (git-file-test:press! "C-/")
  (git-file-test:press! "C-x C-q"))

(test "d in a blob of a commit shows that commit limited to the file"
  (layout:switch-to-buffer lib)
  (git-file-test:menu! "p")
  (git-file-test:press! "p")
  (git-file-test:menu! "d")
  (check-equal? "*git-revision: repo*" (substring (git-file-test:shown) 0 20)))

(test "files:directory of a blob is its file's folder in the working tree, or the repository's root while that folder is gone, as Magit's blob buffers"
  (git-test/repositories:write-file! "repo/pkg/mod.py" "x = 1\n")
  (git-test/repositories:git! "repo" "add" "pkg/mod.py")
  (git-test/repositories:git! "repo" "commit" "-qm" "Add pkg" "--" "pkg/mod.py")
  (layout:switch-to-buffer lib)
  (git-status-test:take-asked!)
  (git-status-test:answer! "HEAD" "pkg/mod.py")
  (git-file-test:menu! "v")
  (let ([b (views:buffer (git-file-test:view))])
    (check-equal? (list "mod.py.~" (git-status-test:path "repo/pkg/")) (list (substring (buffers:name b) 0 8) (files:directory b)))
    (git-test/repositories:git! "repo" "rm" "-q" "pkg/mod.py")
    (check-equal? (list #f (git-status-test:path "repo/")) (list (file-exists? (git-status-test:path "repo/pkg")) (files:directory b))))
  (layout:switch-to-buffer lib))

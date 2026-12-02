(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (modes) (options) (transient) (editing) (undo)
        (git) (git-mode) (git-diff) (git-log) (git-status) (chez-scheme) (git-file) (transient-test) (git-status-test)
        (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(define git! git-test/repositories:git!)

(define lib (git-file-test:visit! "repo" "lib.py"))

(define (short-status . paths) (apply git-status-test:short "repo" paths))

(define (menu-messages-during key)
  (map condition-message (test-runner:reports-during (lambda () (git-file-test:menu! key)))))

(test "C-c M-g in a file buffer of a repository shows the file menu: file actions, inspecting, navigating, more actions"
  (git-status-test:press! "C-c M-g")
  (check-equal? '("File"
                  ("File actions" ("s" "Stage") ("u" "Unstage") (", x" "Untrack") (", r" "Rename") (", k" "Delete") (", c" "Checkout"))
                  ("Inspect" ("D" "Diff...") ("d" "Diff") ("L" "Log...") ("l" "Log") ("t" "Trace"))
                  ("Navigate" ("p" "Prev blob") ("n" "Next blob") ("v" "Goto blob") ("V" "Goto file") ("g" "Goto status") ("G" "Goto magit"))
                  ("More actions" ("c" "Commit")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "C-c M-g in a buffer visiting no file shows the other menu: actions that read their files, and Goto"
  (let ([scratch (buffers:make (buffers:free-name "*scratch*") "")])
    (layout:switch-to-buffer scratch)
    (git-status-test:press! "C-c M-g")
    (check-equal? '("File"
                    ("File actions" ("s" "Stage") ("u" "Unstage") ("x" "Untrack") ("r" "Rename") ("k" "Delete") ("c" "Checkout"))
                    ("Navigate" ("g" "Goto status") ("G" "Goto magit")))
                  (transient-test:menu))
    (git-status-test:press! "C-g")
    (check-equal? '("Not inside a Git repository") (menu-messages-during "G"))
    (layout:switch-to-buffer lib)))

(test "s stages the visited file whole; u unstages it"
  (git-file-test:menu! "s")
  (check-equal? "M  lib.py\n" (short-status "lib.py"))
  (git-file-test:menu! "u")
  (check-equal? " M lib.py\n" (short-status "lib.py"))
  (git! "repo" "add" "lib.py")
  (git! "repo" "reset" "-q" "--" "lib.py"))

(test "s on an ignored file asks Visited file is ignored; stage anyway?, and stages with --force on y"
  (git-test/repositories:write-file! "repo/.gitignore" "skipped.txt\n")
  (git-test/repositories:write-file! "repo/skipped.txt" "x\n")
  (git-file-test:visit! "repo" "skipped.txt")
  (git-status-test:take-asked!)
  (git-status-test:answer! #f)
  (check-equal? '("Abort") (menu-messages-during "s"))
  (git-status-test:answer! #t)
  (git-file-test:menu! "s")
  (check-equal? '("Visited file is ignored; stage anyway?" "Visited file is ignored; stage anyway?") (git-status-test:take-asked!))
  (check-equal? "A  skipped.txt\n" (short-status "skipped.txt"))
  (git! "repo" "rm" "-q" "--cached" "skipped.txt")
  (layout:switch-to-buffer lib))

(test ", x asks Untrack file, the visited one by default, and untracks it, keeping it in the working tree"
  (git! "repo" "add" "new.txt")
  (git-status-test:answer! "new.txt")
  (git-status-test:take-asked!)
  (git-file-test:menu! ", x")
  (check-equal? '("Untrack file (default lib.py): ") (git-status-test:take-asked!))
  (check-equal? "?? new.txt\n" (short-status "new.txt")))

(test ", r asks the file and the destination, moves a tracked file with git mv, and its buffer visits the new path"
  (git! "repo" "commit" "-qam" "Everything")
  (git-status-test:answer! "lib.py" (git-test/repositories:path "repo/moved.py"))
  (git-status-test:take-asked!)
  (git-file-test:menu! ", r")
  (check-equal? '("Rename file (default lib.py): " "Move lib.py to destination: ") (git-status-test:take-asked!))
  (check-equal? "R  lib.py -> moved.py\n" (short-status "lib.py" "moved.py"))
  (check-equal? (git-test/repositories:path "repo/moved.py") (files:path lib)))

(test ", r refuses a modified buffer, a destination that exists and a destination folder that does not"
  (layout:switch-to-buffer lib)
  (git-file-test:go-to-line! 1)
  (test-user:type! "x")
  (git-status-test:answer! "moved.py" (git-test/repositories:path "repo/again.py"))
  (check-equal? '("Save moved.py before moving it") (menu-messages-during ", r"))
  (test-user:press! "C-/")
  (git-status-test:answer! "moved.py" (git-test/repositories:path "repo/other.txt"))
  (check-equal? (list (string-append (git-test/repositories:path "repo/other.txt") " already exists")) (menu-messages-during ", r"))
  (git-status-test:answer! "moved.py" (git-test/repositories:path "repo/none/x.py"))
  (check-equal? (list (string-append "Destination directory " (git-test/repositories:path "repo/none") "/ does not exist"))
                (menu-messages-during ", r")))

(test ", k asks Delete file and deletes a tracked file with git rm, asking nothing more; an untracked one as a file"
  (git-test/repositories:write-file! "repo/doomed.txt" "x\n")
  (git! "repo" "add" "doomed.txt")
  (git! "repo" "commit" "-qm" "doomed")
  (git-status-test:answer! "doomed.txt")
  (git-status-test:take-asked!)
  (git-file-test:menu! ", k")
  (check-equal? '("Delete file (default moved.py): ") (git-status-test:take-asked!))
  (check-equal? "D  doomed.txt\n" (short-status "doomed.txt"))
  (git-status-test:answer! "new.txt")
  (git-file-test:menu! ", k")
  (check (not (file-exists? (git-test/repositories:path "repo/new.txt")))))

(test ", c asks a revision and a file of it, and checks the file out from it"
  (git-status-test:take-asked!)
  (git-test/repositories:write-file! "repo/other.txt" "changed\n")
  (git-status-test:answer! "HEAD~1" "other.txt")
  (git-file-test:menu! ", c")
  (check-equal? '("Checkout from revision (default main): " "Checkout file: ") (git-status-test:take-asked!))
  (check-equal? "other\n" (call-with-input-file (git-test/repositories:path "repo/other.txt") get-string-all)))

(test "d saves the buffer and shows HEAD's diff against the working tree limited to the file, in a buffer locked to it, at point's line"
  (layout:switch-to-buffer lib)
  (git-file-test:go-to-line! 5)
  (test-user:type! "edit ")
  (git-file-test:menu! "d")
  (check (not (buffers:modified? lib)))
  (check-equal? "*git-diff: repo*<HEAD -- moved.py>" (git-file-test:shown))
  (check (buffers:with-buffer (views:buffer (git-file-test:view)) (git-mode:locked?)))
  (check (string=? "+edit" (substring (git-status-test:point-line) 0 5))))

(test "l shows the log of the current branch limited to the file in a buffer locked to it; C-u follows renames"
  (layout:switch-to-buffer lib)
  (git-file-test:menu! "l")
  (check-equal? "*git-log: repo*<main -- moved.py>" (git-file-test:shown))
  (layout:switch-to-buffer lib)
  (git-status-test:press! "C-c M-g")
  (git-status-test:press! "C-u l")
  (check (member "--follow" (buffers:with-buffer (views:buffer (git-file-test:view)) (git-log:arguments)))))

(test "D and L show the diff and log menus starting with the visited file"
  (layout:switch-to-buffer lib)
  (git-file-test:menu! "D")
  (check (member '("- -" "Limit to files" "*-- moved.py") (cadr (transient-test:menu))))
  (git-status-test:press! "C-g")
  (git-file-test:menu! "L")
  (check (exists (lambda (group) (member '("- -" "Limit to files" "*-- moved.py") (cdr group))) (cdr (transient-test:menu))))
  (git-status-test:press! "C-g"))

(test "t traces the lines of the definition at point, as the outline has it, mapped to HEAD's text"
  (git-test/repositories:write-file! "repo/code.sls" "(define (one) 1)\n\n(define (two)\n  2)\n")
  (git! "repo" "add" "code.sls")
  (git! "repo" "commit" "-qm" "Code")
  (let ([code (git-file-test:visit! "repo" "code.sls")])
    (buffers:insert! code 1 ";; above\n")
    (git-file-test:go-to-line! 5)
    (git-file-test:menu! "t")
    (check (member "-L3,4:code.sls" (buffers:with-buffer (views:buffer (git-file-test:view)) (git-log:arguments))))
    (layout:switch-to-buffer code)
    (git-file-test:go-to-line! 1)
    (check-equal? '("No function at point found") (menu-messages-during "t"))
    (layout:switch-to-buffer lib)))

(test "g shows the status buffer with point on the visited file's changed line"
  (layout:switch-to-buffer lib)
  (git-file-test:go-to-line! 5)
  (git-file-test:menu! "g")
  (check (git-status:buffer? (views:buffer (git-file-test:view))))
  (check (string=? "+edit" (substring (git-status-test:point-line) 0 5))))

(test "G asks for one of the repository's Git buffers and shows it"
  (layout:switch-to-buffer lib)
  (git-status-test:answer! "*git: repo*")
  (git-status-test:take-asked!)
  (git-file-test:menu! "G")
  (check-equal? '("Display Git buffer: ") (git-status-test:take-asked!))
  (check-equal? "*git: repo*" (git-file-test:shown)))

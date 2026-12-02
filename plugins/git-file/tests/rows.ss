(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (options) (keys) (editing)
        (undo) (commands) (git) (git-mode) (git-log) (git-status) (git-file) (chez-scheme) (python) (transient-test)
        (git-status-test) (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(define git! git-test/repositories:git!)

(define lib (git-file-test:visit! "repo" "lib.py"))

(define (messages-during keys)
  (map condition-message (test-runner:reports-during (lambda () (git-file-test:press! keys)))))

(define (bytes . parts)
  (let-values ([(out extract) (open-bytevector-output-port)])
    (for-each (lambda (p) (put-bytevector out (if (string? p) (string->utf8 p) p))) parts)
    (extract)))

(define logged '())

(define (note-log next repository revisions arguments files)
  (set! logged (list revisions arguments files)))

(test "git-file:update-index writes an {index} blob's text back with the file's byte-order mark and CR LF ends, as Magit writes with the coding it read"
  (call-with-port (open-file-output-port (git-test/repositories:path "repo/dos.txt") (file-options no-fail))
    (lambda (p) (put-bytevector p (bytes #vu8(#xEF #xBB #xBF) "one\r\ntwo\r\nthree\r\n"))))
  (git! "repo" "add" "dos.txt")
  (git! "repo" "commit" "-qm" "dos")
  (call-with-port (open-file-output-port (git-test/repositories:path "repo/dos.txt") (file-options no-fail))
    (lambda (p) (put-bytevector p (bytes #vu8(#xEF #xBB #xBF) "one\r\ntwo\r\nthree\r\nfour\r\n"))))
  (git! "repo" "add" "dos.txt")
  (git-file-test:visit! "repo" "dos.txt")
  (git-file-test:menu! "p")
  (check-equal? "dos.txt.~{index}~" (git-file-test:shown))
  (git-file-test:press! "C-x C-q")
  (git-file-test:go-to-line! 2)
  (test-user:type! "2")
  (git-status-test:answer! #t)
  (views:call-with-view (git-file-test:view) (lambda () (commands:run git-file:update-index)))
  (git-status-test:settle!)
  (check-equal? (bytes #vu8(#xEF #xBB #xBF) "one\r\n2two\r\nthree\r\nfour\r\n") (git! "repo" "show" ":dos.txt")))

(test "git-file:update-index answered no says Abort, raises nothing and writes nothing"
  (git-status-test:take-said!)
  (git-status-test:answer! #f)
  (check-equal? '() (map condition-message (test-runner:reports-during
                                             (lambda () (views:call-with-view (git-file-test:view) (lambda () (commands:run git-file:update-index)))
                                                        (git-status-test:settle!)))))
  (check-equal? '("Abort") (git-status-test:take-said!))
  (git-file-test:press! "C-/")
  (git-file-test:press! "C-x C-q")
  (layout:switch-to-buffer lib))

(test "l with the region over lines 2 and 3, ending at line 4's start, logs -L2,3, leaving line 4 out as Magit does"
  (advice-add! git-log:show-locked note-log)
  (let ([doc (buffers:document lib)] [v (git-file-test:view)])
    (views:set-mark! v (document:line-start doc 2))
    (views:set-point! v (document:line-start doc 4))
    (git-file-test:menu! "l")
    (views:set-mark! v #f))
  (check (member "-L2,3:lib.py" (cadr logged)))
  (check-equal? '() (caddr logged)))

(test "t with git-file:definition-name giving a name traces -L:NAME, the name quoted for git, with the word end where names hold -"
  (let ([named (lambda (next buffer position) "a-b.c*")])
    (advice-add! git-file:definition-name named)
    (git-file-test:menu! "t")
    (check (member "-L:a-b\\.c\\*:lib.py" (cadr logged)))
    (git-test/repositories:write-file! "repo/code.sls" "(define (a-b) 1)\n")
    (git! "repo" "add" "code.sls")
    (git! "repo" "commit" "-qm" "code")
    (git-file-test:visit! "repo" "code.sls")
    (git-file-test:menu! "t")
    (check (member "-L:a-b\\.c\\*\\( \\|$\\):code.sls" (cadr logged)))
    (advice-remove! git-file:definition-name named))
  (advice-remove! git-log:show-locked note-log)
  (layout:switch-to-buffer lib))

(test "c shows the commit menu"
  (git-file-test:menu! "c")
  (check-equal? "Commit" (car (transient-test:menu)))
  (git-status-test:press! "C-g"))

(test ", x on a file with staged and unstaged changes fails as git refuses; with C-u it untracks it anyway"
  (git-test/repositories:write-file! "repo/other.txt" "staged\n")
  (git! "repo" "add" "other.txt")
  (git-test/repositories:write-file! "repo/other.txt" "work\n")
  (git-status-test:take-said!)
  (git-status-test:answer! "other.txt")
  (check (pair? (test-runner:reports-during (lambda () (git-file-test:menu! ", x")))))
  (check (exists (lambda (s) (and (> (string-length s) 10) (string=? "Git error:" (substring s 0 10)))) (git-status-test:take-said!)))
  (check-equal? "MM other.txt\n" (git-status-test:short "repo" "other.txt"))
  (git-status-test:answer! "other.txt")
  (git-status-test:press! "C-c M-g")
  (git-status-test:press! "C-u , x")
  (check-equal? "D  other.txt\n?? other.txt\n" (git-status-test:short "repo" "other.txt"))
  (git! "repo" "add" "other.txt"))

(test "RET bound to git-mode:visit-worktree-file in git-mode:file-section-keys visits the working tree's file from a staged change"
  (git-test/repositories:write-file! "repo/lib.py" "L1 ada\nL3 bob\nL4 again\nL5 bob\nL6\nL7\nL8\n")
  (git! "repo" "add" "lib.py")
  (keys:bind! git-mode:file-section-keys "RET" git-mode:visit-worktree-file)
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:show-files! '(staged . #f))
  (git-status-test:go-to-in! "-L4 staged" '(file . "lib.py") '(staged . #f))
  (git-status-test:press! "RET")
  (check-equal? "lib.py" (git-file-test:shown))
  (keys:unbind! git-mode:file-section-keys "RET"))

(test "the index's version of a conflicted file is the working tree's file"
  (git-test/repositories:conflict! "conflicted")
  (let ([f (git-file-test:visit! "conflicted" "f.txt")])
    (git-status-test:answer! "{index}" "f.txt")
    (git-file-test:menu! "v")
    (check-equal? "f.txt" (git-file-test:shown))
    (check (eq? f (views:buffer (git-file-test:view))))))

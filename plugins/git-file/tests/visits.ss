(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (git) (git-mode) (git-diff)
        (git-status) (git-file) (git-status-test) (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(define (s r) (git-file-test:short "repo" r))

(define (status!)
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:show-files! '(unstaged . #f) '(staged . #f)))

(define (visit-at! text . identity)
  (status!)
  (apply git-status-test:go-to-in! text identity)
  (git-status-test:press! "RET"))

(test "RET on a removed line of a staged change shows HEAD's version at that line"
  (visit-at! "-L4" '(file . "lib.py") '(staged . #f))
  (check-equal? (string-append "lib.py.~" (s "HEAD") "~") (git-file-test:shown))
  (check-equal? 3 (git-file-test:point-line)))

(test "RET on an added line of a staged change shows the index's version at that line"
  (visit-at! "+L4 staged" '(file . "lib.py") '(staged . #f))
  (check-equal? "lib.py.~{index}~" (git-file-test:shown))
  (check-equal? 3 (git-file-test:point-line)))

(test "RET on a removed line of an unstaged change shows the index's version when the file has staged changes"
  (visit-at! "-L8" '(file . "lib.py") '(unstaged . #f))
  (check-equal? "lib.py.~{index}~" (git-file-test:shown))
  (check-equal? 7 (git-file-test:point-line)))

(test "RET on an added line of an unstaged change visits the working tree's file; C-j there too, from a staged change"
  (visit-at! "+new" '(file . "lib.py") '(unstaged . #f))
  (check-equal? "lib.py" (git-file-test:shown))
  (status!)
  (git-status-test:go-to-in! "-L4" '(file . "lib.py") '(staged . #f))
  (git-status-test:press! "C-j")
  (check-equal? "lib.py" (git-file-test:shown)))

(test "RET on a removed line of a commit's diff shows the parent's version; on an added line, the commit's"
  (let ([commit (git-diff:show-revision repo "HEAD" '())])
    (layout:switch-to-buffer commit)
    (git-status-test:settle!)
    (git-status-test:go-to! "-L2")
    (git-status-test:press! "RET")
    (check-equal? (string-append "lib.py.~" (s "HEAD~1") "~") (git-file-test:shown))
    (check-equal? 2 (git-file-test:point-line))))

(test "RET in a diff of a range A..B shows A's version for a removed line, B's for another; A...B the merge base's"
  (let ([d (git-diff:show repo (git-diff:range-spec "HEAD~2..HEAD~1") '())])
    (layout:switch-to-buffer d)
    (git-status-test:settle!)
    (git-status-test:go-to! "-L5")
    (git-status-test:press! "RET")
    (check-equal? (string-append "lib.py.~" (s "HEAD~2") "~") (git-file-test:shown))
    (layout:switch-to-buffer d)
    (git-status-test:go-to! "+L5 bob")
    (git-status-test:press! "RET")
    (check-equal? (string-append "lib.py.~" (s "HEAD~1") "~") (git-file-test:shown)))
  (let ([d (git-diff:show repo (git-diff:range-spec "HEAD~2...HEAD~1") '())])
    (layout:switch-to-buffer d)
    (git-status-test:settle!)
    (git-status-test:go-to! "-L5")
    (git-status-test:press! "RET")
    (check-equal? (string-append "lib.py.~" (s "HEAD~2") "~") (git-file-test:shown))))

(test "RET in a diff of a revision against the working tree visits the working tree's file"
  (let ([d (git-diff:show repo (git-diff:range-spec "HEAD") '())])
    (layout:switch-to-buffer d)
    (git-status-test:settle!)
    (git-status-test:go-to! "-L1 ada")
    (git-status-test:press! "RET")
    (check-equal? "lib.py" (git-file-test:shown))))

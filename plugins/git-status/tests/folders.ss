(import (tuna) (test) (test-user) (options) (ask) (buffers) (views) (layout) (layout-split) (files) (minibuffer)
        (file-picker) (project-commands) (git) (git-mode) (git-status) (git-status-test) (completion-test picking)
        (git-test repositories))

(define repo (git-status-test:sample! "repo"))

(git-test/repositories:write-file! "repo/src/deep.txt" "deep\n")

(options:set! ask:file-name-reader file-picker:read-file-name)

(define (question)
  (let ([shown (test-user:elements (test-user:screen) "minibuffer-question")])
    (and (pair? shown) (test-user:element-text (car shown)))))

(layout:switch-to-buffer (files:visit (git-status-test:path "repo/src/deep.txt")))

(git-status-test:press! "C-x g")

(test "files:directory of the status buffer is the repository's root, not the folder of the file C-x g was typed in"
  (check-equal? "*git: repo*" (git-status-test:shown-buffer))
  (check-equal? (git-status-test:path "repo/") (files:directory (views:buffer (git-status-test:view)))))

(test "C-x C-f in the status buffer reads a file name starting in the repository's root"
  (test-user:press! "C-x C-f")
  (check-equal? "~/repo/" (minibuffer:input (minibuffer:current-prompt)))
  (check-equal? '() (completion-test/picking:quit!)))

(test "C-x p f in the status buffer reads a file of the repository's project"
  (test-user:press! "C-x p f")
  (check-equal? "Find file in ~/repo/: " (question))
  (check-equal? '() (completion-test/picking:quit!)))

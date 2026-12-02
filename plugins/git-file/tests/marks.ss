(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (git) (diff-gutter)
        (git-file) (git-status-test) (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(define lib (git-file-test:visit! "repo" "lib.py"))

(define (hunks b)
  (map (lambda (h) (list (document:line (buffers:document b) (diff-gutter:hunk-start h)) (diff-gutter:hunk-kind h) (diff-gutter:hunk-staged? h)))
       (diff-gutter:current-hunks b)))

(define (index-text) (git-status-test:git-out "repo" "show" ":lib.py"))

(test "a tracked file is marked against HEAD's text and the index's: line 1 changed, line 3 staged, line 6 added, line 8 deleted"
  (check-equal? '((1 changed #f) (3 changed #t) (6 added #f) (8 deleted #f)) (hunks lib)))

(test "C-x v S writes the buffer's line into the index, unsaved text included, and the mark turns staged when git's command ends"
  (git-file-test:go-to-line! 1)
  (git-file-test:press! "C-x v S")
  (check-equal? "L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8\n" (index-text))
  (check-equal? '((1 changed #t) (3 changed #t) (6 added #f) (8 deleted #f)) (hunks lib)))

(test "C-x v U puts HEAD's lines back into the index for the hunk at point"
  (git-file-test:go-to-line! 3)
  (git-file-test:press! "C-x v U")
  (check-equal? "L1 work\nL3 bob\nL4\nL5 bob\nL6\nL7\nL8\n" (index-text))
  (check-equal? '((1 changed #t) (3 changed #f) (6 added #f) (8 deleted #f)) (hunks lib)))

(test "a git command run outside the marks, staging the whole file, refreshes them"
  (git-file-test:menu! "s")
  (check-equal? '((1 changed #t) (3 changed #t) (6 added #t) (8 deleted #t)) (hunks lib)))

(test "a file git does not track has no marks and no gutter"
  (let ([fresh (git-file-test:visit! "repo" "new.txt")])
    (check-equal? '() (diff-gutter:current-hunks fresh))
    (check (null? (test-user:elements (test-user:screen) "view-gutter")))
    (layout:switch-to-buffer lib)))

(test "a file under the ident filter is compared as the working tree has it, so its expanded $Id$ is no change"
  (git-test/repositories:write-file! "repo/.gitattributes" "id.txt ident\n")
  (git-test/repositories:write-file! "repo/id.txt" "$Id$\nplain\n")
  (git-test/repositories:git! "repo" "add" ".gitattributes" "id.txt")
  (git-test/repositories:git! "repo" "commit" "-qm" "id")
  (delete-file (git-test/repositories:path "repo/id.txt"))
  (git-test/repositories:git! "repo" "checkout" "--" "id.txt")
  (let ([id (git-file-test:visit! "repo" "id.txt")])
    (check (not (string=? "$Id$\n" (substring (git-file-test:text) 0 5))))
    (check-equal? '() (diff-gutter:current-hunks id))
    (layout:switch-to-buffer lib)))

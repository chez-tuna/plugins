(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (files) (status-line) (git) (git-mode)
        (git-status) (git-branches) (transient-test) (git-status-test) (git-branches-test) (status-line-test) (git-test repositories))

(define repo (git-branches-test:refs! "repo"))

(define git! git-test/repositories:git!)

(define (visit! name)
  (let ([b (files:visit (git-status-test:path name))])
    (layout:switch-to-buffer b)
    b))

(define (field) (status-line-test:segment-text (layout:selected-view) "git-branches:segment"))

;; A segment whose show procedure gives #f is drawn empty.
(define (nothing?) (member (field) '(#f "")))

(define (field-becomes! text)
  (test-runner:wait-until (lambda () (equal? text (field)))))

(test "a modified file's status line shows Git:main before the major mode; an unmodified one Git-main"
  (visit! "repo/a.py")
  (field-becomes! "Git:main")
  (let ([names (status-line-test:segment-names (layout:selected-view))])
    (check (> (length (member "git-branches:segment" names)) (length (member "status-line:major-mode" names)))))
  (git! "repo" "checkout" "-q" "--" "a.py")
  (files:revert-from-file (views:buffer (layout:selected-view)))
  (field-becomes! "Git-main"))

(test "a file added to the index shows Git@main; taken out of the index, it is untracked and shows nothing"
  (git-test/repositories:write-file! "repo/added.txt" "x\n")
  (git! "repo" "add" "added.txt")
  (visit! "repo/added.txt")
  (field-becomes! "Git@main")
  (git! "repo" "rm" "-q" "--cached" "added.txt")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (test-runner:wait-until nothing?))

(test "an untracked file, a file outside a repository and a buffer with no file show nothing"
  (visit! "repo/new.txt")
  (git-status-test:settle!)
  (check (nothing?))
  (git-test/repositories:write-file! "outside/o.txt" "o\n")
  (visit! "outside/o.txt")
  (check (nothing?))
  (layout:switch-to-buffer (buffers:make "plain" ""))
  (check (nothing?)))

(test "git-branches:segment-display chooses Git alone, or the mark and branch without it"
  (visit! "repo/a.py")
  (field-becomes! "Git-main")
  (options:set! git-branches:segment-display (git-branches:display backend))
  (field-becomes! "Git")
  (options:set! git-branches:segment-display (git-branches:display no-backend))
  (field-becomes! "-main")
  (options:unset! git-branches:segment-display))

(test "a checkout made outside Tuna is followed through the git folder's HEAD, and a commit through its index; a detached HEAD shows its short hash"
  (git! "repo" "stash" "-q")
  (git! "repo" "checkout" "-q" "topic")
  (field-becomes! "Git-topic")
  (git! "repo" "checkout" "-q" "--detach")
  (field-becomes! (string-append "Git-" (substring (git-branches-test:out "repo" "rev-parse" "--short" "HEAD") 0 7)))
  (git! "repo" "checkout" "-q" "main")
  (git! "repo" "stash" "pop" "-q" "--index")
  (field-becomes! "Git-main")
  (git-test/repositories:write-file! "repo/a.py" "changed\n")
  (git! "repo" "add" "a.py")
  (field-becomes! "Git:main")
  (git! "repo" "commit" "-qm" "outside" "--" "a.py")
  (field-becomes! "Git-main"))

(test "a refresh of a repository reads the states of all its buffers' files in one call"
  (for-each (lambda (name) (visit! name) (test-runner:wait-until (lambda () (not (nothing?))))) '("repo/b.txt" "repo/long.txt" "repo/a.py"))
  (let* ([calls '()]
         [counting (lambda (original repository paths) (set! calls (cons paths calls)) (original repository paths))])
    (advice-add! git:file-states counting)
    (git:run repo '("tag" "counted"))
    (test-runner:wait-until (lambda () (pair? calls)))
    (git-status-test:settle!)
    (advice-remove! git:file-states counting)
    (check (for-all (lambda (paths) (and (member "a.py" paths) (member "b.txt" paths) (member "long.txt" paths))) calls))))

(test "a click on the field shows the branch menu for the file's repository in that view"
  (visit! "repo/a.py")
  (status-line-test:click! (layout:selected-view) 1 git-branches:segment-keys)
  (test-runner:wait-until (lambda () (let ([m (transient-test:menu)]) (and m (equal? "Branch" (car m))))))
  (test-user:press! "C-g"))

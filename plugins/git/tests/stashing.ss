(import (tuna) (test) (test-runner) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(define write-file! git-test/repositories:write-file!)

(define (out . arguments) (utf8->string (apply git! "repo" arguments)))

(git-test/repositories:sample! "repo")

(define repo (git:find-repository (git-test/repositories:path "repo")))

(git! "repo" "config" "user.name" "Tuna")
(git! "repo" "config" "user.email" "tuna@example.org")

(define (short) (out "status" "--short"))

(define (stash! message part including)
  (let ([commit (git:stash-create repo message part including)])
    (when commit (git:stash-store repo commit message))
    commit))

(test "a stash of both parts holds the index and the working tree, as git stash's does, changing no file; storing it lists it"
  (let ([before (short)])
    (check (stash! "On main: work" (git:stash-part both) (git:stash-including tracked)))
    (check-equal? before (short)))
  (check-equal? '(("stash@{0}" "On main: work")) (map (lambda (s) (list (git:stash-name s) (git:stash-subject s))) (git:stashes repo)))
  (check-equal? "b.txt\n" (out "diff" "--name-only" "stash@{0}^1" "stash@{0}^2"))
  (check-equal? "a.py\nb.txt\ngone.txt\n" (out "diff" "--name-only" "stash@{0}^1" "stash@{0}"))
  (check-equal? (out "rev-parse" "HEAD") (out "rev-parse" "stash@{0}^1"))
  (check-equal? (out "show" "stash@{0}:b.txt") (call-with-input-file (git-test/repositories:path "repo/b.txt") get-string-all)))

(test "a stash of the index alone holds only what is staged"
  (check (stash! "On main: index" (git:stash-part index) (git:stash-including tracked)))
  (check-equal? "b.txt\n" (out "diff" "--name-only" "stash@{0}^1" "stash@{0}"))
  (check-equal? (out "show" ":b.txt") (out "show" "stash@{0}:b.txt")))

(test "a stash of the working tree alone has the index as its first parent's tree, so it holds the unstaged changes only"
  (check (stash! "On main: worktree" (git:stash-part worktree) (git:stash-including tracked)))
  (check-equal? "pre-stash index\n" (out "log" "-1" "--format=%s" "stash@{0}^1"))
  (check-equal? "" (out "diff" "--name-only" "stash@{0}^1" "stash@{0}^2"))
  (check-equal? "a.py\nb.txt\ngone.txt\n" (out "diff" "--name-only" "stash@{0}^1" "stash@{0}"))
  (check-equal? (out "rev-parse" "HEAD") (out "rev-parse" "stash@{0}^1^1")))

(test "untracked files go in a third parent when asked; ignored ones only when asked for too; the temporary index is taken out"
  (write-file! "repo/.gitignore" "*.log\n")
  (write-file! "repo/debug.log" "log\n")
  (check (stash! "On main: untracked" (git:stash-part both) (git:stash-including untracked)))
  (check-equal? ".gitignore\nnew.txt\n" (out "ls-tree" "--name-only" "stash@{0}^3"))
  (check (stash! "On main: all" (git:stash-part both) (git:stash-including ignored)))
  (check-equal? ".gitignore\ndebug.log\nnew.txt\n" (out "ls-tree" "--name-only" "stash@{0}^3"))
  (check-equal? '() (filter (lambda (f) (and (> (string-length f) 11) (string=? "index.tuna." (substring f 0 11))))
                            (directory-list (git:repository-git-folder repo)))))

(test "with nothing to stash, git:stash-create gives #f; with no commit yet it raises"
  (delete-file (git-test/repositories:path "repo/debug.log"))
  (git! "repo" "stash" "-q" "-u")
  (check-equal? #f (git:stash-create repo "x" (git:stash-part both) (git:stash-including untracked)))
  (git! "repo" "stash" "pop" "-q")
  (git! "" "init" "-q" "empty")
  (check-raises (test-runner:raised-with 'git:stash-create "You do not have the initial commit yet")
    (git:stash-create (git:find-repository (git-test/repositories:path "empty")) "x" (git:stash-part both) (git:stash-including tracked))))

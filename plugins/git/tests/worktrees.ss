(import (tuna) (test) (test-runner) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(define (path name) (git-test/repositories:path name))

(git-test/repositories:sample! "repo")

(define repo (git:find-repository (path "repo")))

(define (described w)
  (list (git:worktree-path w) (and (git:worktree-commit w) #t) (git:worktree-branch w) (git:worktree-bare? w)
        (git:worktree-detached? w) (git:worktree-locked w) (git:worktree-prunable w)))

(test "git:worktrees gives the main worktree first, then each linked one: its root, commit, branch or detached, lock and prunable state"
  (git! "repo" "worktree" "add" "-q" "-b" "side" (path "side"))
  (git! "repo" "worktree" "add" "-q" "--detach" (path "detached"))
  (git! "repo" "worktree" "lock" "--reason" "on a stick" (path "detached"))
  (check-equal? (list (list (path "repo/") #t "main" #f #f #f #f)
                      (list (path "detached/") #t #f #f #t "on a stick" #f)
                      (list (path "side/") #t "side" #f #f #f #f))
                (map described (git:worktrees repo)))
  (check-raises (test-runner:raised-with 'git:worktree-path "not a worktree") (git:worktree-path "x")))

(test "a worktree whose folder is gone keeps its path and says why it may be pruned"
  (git-test/repositories:run! "" "rm" "-rf" "side")
  (let ([w (caddr (git:worktrees repo))])
    (check-equal? (path "side/") (git:worktree-path w))
    (check (string? (git:worktree-prunable w)))))

(test "the worktree of a bare repository lists the bare repository first, bare, with no commit or branch"
  (git! "" "clone" "-q" "--bare" "repo" "bare.git")
  (git! "bare.git" "worktree" "add" "-q" (path "linked") "main")
  (check-equal? (list (list (path "bare.git/") #f #f #t #f #f #f) (list (path "linked/") #t "main" #f #f #f #f))
                (map described (git:worktrees (git:find-repository (path "linked"))))))

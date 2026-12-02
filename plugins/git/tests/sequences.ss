(import (tuna) (test) (test-runner) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(define (out . arguments) (utf8->string (apply git! "repo" arguments)))

(define (line . arguments) (let ([s (apply out arguments)]) (substring s 0 (fx- (string-length s) 1))))

(define (fails! . arguments) (git-test/repositories:run! "repo" "sh" "-c" (string-append "git " (apply string-append (map (lambda (a) (string-append " '" a "'")) arguments)) " >/dev/null 2>&1 || true")))

(git-test/repositories:rewriting! "repo")

(define repo (git:find-repository (git-test/repositories:path "repo")))

(define (short) (out "status" "--short"))

(define (working name) (call-with-input-file (git-test/repositories:path (string-append "repo/" name)) get-string-all))

(define (step l) (list (git:todo-line-action l) (git:todo-line-options l) (git:todo-line-target l) (git:todo-line-trailer l) (git:todo-line-comment? l)))

(test "with nothing in progress, git:sequence-state is #f"
  (check-equal? #f (git:sequence-state repo)))

(test "a stopped merge: its kind and the commits being merged"
  (fails! "merge" "other")
  (let ([s (git:sequence-state repo)])
    (check-equal? 'merge (git:sequence-kind s))
    (check-equal? (list (line "rev-parse" "other")) (git:sequence-heads s))
    (check-equal? (line "rev-parse" "HEAD") (git:sequence-orig-head s)))
  (git! "repo" "merge" "--abort")
  (check-equal? #f (git:sequence-state repo)))

(test "a stopped rebase: the branch, its base, the stopped commit, the steps left and done"
  (fails! "rebase" "other")
  (let ([s (git:sequence-state repo)])
    (check-equal? 'rebase (git:sequence-kind s))
    (check-equal? "refs/heads/main" (git:sequence-head-name s))
    (check-equal? (line "rev-parse" "other") (git:sequence-onto s))
    (check-equal? (line "rev-parse" "main~4") (git:sequence-stopped s))
    (check-equal? (map (lambda (r) (list "pick" #f (line "rev-parse" r))) '("main~3" "main~2" "main~1" "main"))
                  (map (lambda (l) (list (git:todo-line-action l) (git:todo-line-options l) (git:todo-line-target l))) (git:sequence-todo s)))
    (check-equal? '("Mine g" "Add x" "Edit x" "Polish x") (map git:todo-line-trailer (git:sequence-todo s)))
    (check-equal? '("Mine") (map git:todo-line-trailer (git:sequence-done s)))
    (check-equal? (line "rev-parse" "main") (git:sequence-orig-head s)))
  (git! "repo" "rebase" "--abort"))

(test "a stopped cherry-pick and a stopped revert of several commits, their todo the commits left"
  (fails! "cherry-pick" "other" "clean")
  (let ([s (git:sequence-state repo)])
    (check-equal? 'cherry-pick (git:sequence-kind s))
    (check-equal? (line "rev-parse" "other") (git:sequence-stopped s))
    (check-equal? (line "rev-parse" "HEAD") (git:sequence-onto s))
    (check-equal? '(("pick" "Other") ("pick" "Clean")) (map (lambda (l) (list (git:todo-line-action l) (git:todo-line-trailer l))) (git:sequence-todo s))))
  (git! "repo" "cherry-pick" "--abort")
  (git! "repo" "checkout" "-q" "-b" "reverting" "other")
  (git! "repo" "merge" "-q" "--no-edit" "clean")
  (git-test/repositories:write-file! "repo/f.txt" "a\nB9\nc\n")
  (git! "repo" "commit" "-qam" "Nine")
  (fails! "revert" "--no-edit" "other" "HEAD")
  (let ([s (git:sequence-state repo)])
    (check-equal? 'revert (git:sequence-kind s))
    (check-equal? (line "rev-parse" "other") (git:sequence-stopped s)))
  (git! "repo" "revert" "--abort")
  (git! "repo" "checkout" "-q" "main")
  (git! "repo" "branch" "-D" "reverting"))

(test "git:parse-todo reads both of git's step forms, every action and its short name, commented steps and help; git:write-todo writes them back"
  (let* ([text (string-append
                 "pick 1a # Subject one\n"
                 "p 2b Subject two\n"
                 "fixup -C 3c # Three\n"
                 "f -c 4d\n"
                 "exec make test\n"
                 "b\n"
                 "label onto\n"
                 "merge -C 5e topic # Merge topic\n"
                 "# pick 6f # Commented\n"
                 "\n"
                 "# Rebase 1a..6f onto 0 (9 commands)\n")]
         [lines (git:parse-todo (string->utf8 text) #\#)])
    (check-equal? '(("pick" #f "1a" "Subject one" #f) ("pick" #f "2b" "Subject two" #f) ("fixup -C" #f "3c" "Three" #f)
                    ("fixup -c" #f "4d" #f #f) ("exec" #f "make test" #f #f) ("break" #f #f #f #f) ("label" #f "onto" #f #f)
                    ("merge" "-C 5e" "topic" "Merge topic" #f) ("pick" #f "6f" "Commented" #t) (#f #f #f #f #f) (#f #f #f #f #f))
                  (map step lines))
    (check-equal? '(commit commit commit commit exec bare label merge commit #f #f) (map git:todo-line-kind lines))
    (check-equal? text (utf8->string (git:write-todo lines #\#))))
  (check-equal? "edit 1a # One\n; drop 2b # Two\nexec true\nnoop\n"
                (utf8->string (git:write-todo (list (git:todo-line "edit" #f "1a" "One") (git:commented-todo-line "drop" #f "2b" "Two")
                                                    (git:todo-line "exec" #f "true" #f) (git:todo-line "noop" #f #f #f))
                                              #\;)))
  (check-raises assertion-violation? (git:todo-line 'pick #f "1a" #f))
  (check-raises syntax-violation? (eval '(git:operation mrege) (interaction-environment)))
  (check-raises syntax-violation? (eval '(git:todo-kind comit) (interaction-environment)))
  (check-raises assertion-violation? (git:write-todo '("pick 1a") #\#)))

(test "git:checkout-stage takes our side or theirs and stages it, or writes the conflict back unstaged"
  (fails! "merge" "other")
  (git:checkout-stage repo "f.txt" (git:conflict-stage ours))
  (check-equal? "a\nB2\nc\n" (out "show" ":f.txt"))
  (git:checkout-stage repo "g.txt" (git:conflict-stage theirs))
  (check-equal? "1\ntwo-other\n3\n4\nfive-other\n6\n" (out "show" ":g.txt"))
  (check-equal? "M  g.txt\n" (short))
  (git:checkout-stage repo "f.txt" (git:conflict-stage merge))
  (check-equal? "UU f.txt\nM  g.txt\n" (short))
  (check-equal? "a\n<<<<<<< ours\nB2\n=======\nB1\n>>>>>>> theirs\nc\n" (working "f.txt"))
  (git! "repo" "merge" "--abort"))

(test "git:checkout-stage removes the file when the side taken deleted it"
  (git! "repo" "checkout" "-q" "-b" "deleting" "other~")
  (git! "repo" "rm" "-q" "f.txt")
  (git! "repo" "commit" "-qm" "Delete f")
  (fails! "merge" "other")
  (check-equal? "DU f.txt\n" (out "status" "--short" "f.txt"))
  (git:checkout-stage repo "f.txt" (git:conflict-stage ours))
  (check-equal? "" (out "status" "--short" "f.txt"))
  (check (not (file-exists? (git-test/repositories:path "repo/f.txt"))))
  (git! "repo" "merge" "--abort")
  (git! "repo" "checkout" "-q" "main")
  (git! "repo" "branch" "-D" "deleting")
  (check-raises assertion-violation? (git:checkout-stage repo "f.txt" 'mine)))

(test "git:merge-tree writes the tree merging a revision into HEAD would make, a conflict as marker lines, and changes nothing"
  (let* ([before (short)] [tree (git:merge-tree repo "other")])
    (check-equal? "f.txt\ng.txt\n" (out "diff" "--name-only" "HEAD" tree))
    (check-equal? "a\n<<<<<<< HEAD\nB2\n=======\nB1\n>>>>>>> other\nc\n" (out "show" (string-append tree ":f.txt")))
    (check-equal? before (short)))
  (check-equal? "h.txt\n" (out "diff" "--name-only" "HEAD" (git:merge-tree repo "clean"))))

(test "git:reset-worktree writes a revision's files into the working tree, leaving HEAD and the index"
  (let ([head (line "rev-parse" "HEAD")])
    (git:reset-worktree repo "other")
    (check-equal? head (line "rev-parse" "HEAD"))
    (check-equal? " M f.txt\n M g.txt\n" (short))
    (check-equal? "a\nB1\nc\n" (working "f.txt"))
    (check-equal? "a\nB2\nc\n" (out "show" ":f.txt"))
    (git! "repo" "checkout" "--" ".")))

(test "git:unmerged? holds while a file is unmerged; git:main-branch is init.defaultBranch's branch when it exists, else main, master, trunk or development"
  (check-equal? #f (git:unmerged? repo))
  (fails! "merge" "other")
  (check-equal? #t (git:unmerged? repo))
  (git! "repo" "merge" "--abort")
  (check-equal? "main" (git:main-branch repo))
  (git! "repo" "config" "init.defaultBranch" "clean")
  (check-equal? "clean" (git:main-branch repo))
  (git! "repo" "config" "init.defaultBranch" "gone")
  (check-equal? "main" (git:main-branch repo))
  (git! "repo" "config" "--unset" "init.defaultBranch"))

(test "a stopped git am: the patches from the one it stopped at to the last, each with the commit its From line names and its subject, the applied ones done"
  (git! "repo" "format-patch" "-q" "-o" "../am" "main~5..clean")
  (git! "repo" "format-patch" "-q" "--start-number=2" "-o" "../am" "main~5..other")
  (fails! "am" "../am/0001-Clean.patch" "../am/0002-Other.patch")
  (let ([s (git:sequence-state repo)])
    (check-equal? 'am (git:sequence-kind s))
    (check-equal? (list (list "pick" #f (line "rev-parse" "other") "[PATCH] Other" #f)) (map step (git:sequence-todo s)))
    (check-equal? (list (list "pick" #f (line "rev-parse" "clean") "[PATCH] Clean" #f)) (map step (git:sequence-done s)))
    (check-equal? (line "rev-parse" "other") (git:sequence-stopped s))
    (check-equal? (line "rev-parse" "ORIG_HEAD") (git:sequence-orig-head s)))
  (git! "repo" "am" "--abort")
  (check-equal? #f (git:sequence-state repo)))

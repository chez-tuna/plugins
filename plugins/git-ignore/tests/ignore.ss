(import (tuna) (test) (test-user) (test-runner) (options) (ask) (buffers) (document) (files) (views) (ui) (transient) (git) (git-mode)
        (git-status) (git-ignore) (transient-test) (git-status-test) (git-ignore-test) (git-test repositories))

(define repo (git-ignore-test:repository!))

(define git! git-ignore-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define offered '())

(let ([read (ask:line-with-candidates-reader)])
  (options:set! ask:line-with-candidates-reader (lambda (q candidates default) (set! offered candidates) (read q candidates default))))

(define (untracked-row! name)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(untracked . #f)))
  (git-status-test:settle!)
  (git-status-test:go-to-section! (cons 'file name) '(untracked . #f)))

(test "i shows the ignore menu; g names the global excludes file, or says it is not set; level 7 adds the index flags"
  (git-status-test:press! "i")
  (check-equal? '("Gitignore" ("Gitignore" ("t" "shared at toplevel (.gitignore)") ("s" "shared in subdirectory (path/to/.gitignore)")
                               ("p" "privately (.git/info/exclude)") ("g" "privately for all repositories (core.excludesfile is not set)")))
                (transient-test:menu))
  (git-status-test:press! "C-g")
  (options:set! transient:default-level 7)
  (git-status-test:press! "i")
  (check-equal? '(("Skip worktree" ("w" "do skip worktree") ("W" "do not skip worktree"))
                  ("Assume unchanged" ("u" "do assume unchanged") ("U" "do not assume unchanged")))
                (cddr (transient-test:menu)))
  (git-status-test:press! "C-g")
  (options:unset! transient:default-level))

(test "i g with core.excludesFile unset says so before asking anything"
  (check-equal? '((git-ignore:everywhere "Variable core.excludesFile isn't set")) (git-status-test:press-reporting! "i g"))
  (check-equal? '() (asked)))

(test "i t on an untracked file asks the rule among the untracked paths and their globs, /FILE by default, appends it to .gitignore and stages it"
  (untracked-row! "debug.log")
  (answer! "")
  (git-status-test:press! "i t")
  (check-equal? '("File or pattern to ignore (default /debug.log): ") (asked))
  (check-equal? '("*.log" "*.o" "*.patch" "/build/" "/build/*.o" "/build/out.o" "/debug.log" "/fix.patch") offered)
  (check-equal? "/debug.log\n" (git-status-test:read-file "repo/.gitignore"))
  (check-equal? '("add" "--" ".gitignore") (last-command))
  (check (git-status-test:contains? (git-status-test:short "repo") "A  .gitignore")))

(test "on an untracked folder's row the default is /FOLDER/; a file without a final newline gets one before the rule"
  (git-test/repositories:write-file! "repo/.gitignore" "/debug.log")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (untracked-row! "build/")
  (answer! "")
  (git-status-test:press! "i t")
  (check-equal? '("File or pattern to ignore (default /build/): ") (asked))
  (check-equal? "/debug.log\n/build/\n" (git-status-test:read-file "repo/.gitignore")))

(test "a rule's backslashes are doubled; with no file at point and nothing typed, Nothing selected"
  (git-status-test:go-to! "Head:")
  (answer! "a\\b")
  (git-status-test:press! "i t")
  (asked)
  (check-equal? "/debug.log\n/build/\na\\\\b\n" (git-status-test:read-file "repo/.gitignore"))
  (answer! "")
  (check-equal? '((git-ignore "Nothing selected")) (git-status-test:press-reporting! "i t"))
  (check-equal? '("File or pattern to ignore: ") (asked)))

(test "a buffer visiting .gitignore, unmodified, shows the rule after the command"
  (let ([b (files:visit (git-status-test:path "repo/.gitignore"))])
    (answer! "*.patch")
    (git-status-test:press! "i t")
    (asked)
    (check-equal? "/debug.log\n/build/\na\\\\b\n*.patch\n" (document:text (buffers:document b)))
    (buffers:kill! b)))

(test "i s asks the folder, the file at point's by default, then a rule among the paths relative to it, a folder of untracked files itself as /"
  (git! "rm" "-q" "--cached" ".gitignore")
  (delete-file (git-status-test:path "repo/.gitignore"))
  (git-test/repositories:write-file! "repo/build/more.o" "m\n")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:take-folders!)
  (untracked-row! "build/")
  (answer! (git-status-test:path "repo/build") "")
  (git-status-test:press! "i s")
  (check-equal? '("Limit rule to files in: " "File or pattern to ignore (default /): ") (asked))
  (check-equal? (list (git-status-test:path "repo/build/")) (git-status-test:take-folders!))
  (check-equal? '("*.o" "/" "/more.o" "/out.o") offered)
  (git-test/repositories:run! "repo" "rm" "-f" "build/.gitignore")
  (git! "reset" "-q")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(test "i s writes the rule into the folder's own .gitignore and stages it"
  (git-status-test:go-to! "Head:")
  (answer! (git-status-test:path "repo/build") "/out.o")
  (git-status-test:press! "i s")
  (asked)
  (check-equal? "/out.o\n" (git-status-test:read-file "repo/build/.gitignore"))
  (check-equal? '("add" "--" "build/.gitignore") (last-command)))

(test "i p writes .git/info/exclude, making its folder, and stages nothing"
  (git-test/repositories:run! "repo" "rm" "-rf" ".git/info")
  (answer! "/fix.patch")
  (let ([n (length (git:commands repo))])
    (git-status-test:press! "i p")
    (asked)
    (check-equal? n (length (git:commands repo))))
  (check-equal? "/fix.patch\n" (git-status-test:read-file "repo/.git/info/exclude")))

(test "i g with core.excludesFile set appends to that file"
  (git-test/repositories:git! "" "config" "--global" "core.excludesFile" "~/global-ignore")
  (git-status-test:press! "i")
  (check-equal? '("g" "privately for all repositories (~/global-ignore)") (list-ref (cadr (transient-test:menu)) 4))
  (answer! "*.log")
  (git-status-test:press! "g")
  (asked)
  (check-equal? "*.log\n" (git-status-test:read-file "global-ignore")))

(test "i w asks among tracked files not skipped; i W takes the only skipped one without asking; none says No file choices"
  (options:set! transient:default-level 7)
  (git-status-test:go-to! "Head:")
  (answer! "a.txt")
  (git-status-test:press! "i w")
  (check-equal? '("Skip worktree for: ") (asked))
  (check-equal? '("update-index" "--skip-worktree" "--" "a.txt") (last-command))
  (git-status-test:press! "i W")
  (check-equal? '() (asked))
  (check-equal? '("update-index" "--no-skip-worktree" "--" "a.txt") (last-command))
  (check-equal? '((git-ignore "No file choices")) (git-status-test:press-reporting! "i W"))
  (options:unset! transient:default-level))

(test "i u and i U set and clear assume-unchanged the same way"
  (options:set! transient:default-level 7)
  (answer! "b.txt")
  (git-status-test:press! "i u")
  (check-equal? '("Assume file to be unchanged: ") (asked))
  (check-equal? '("update-index" "--assume-unchanged" "--" "b.txt") (last-command))
  (git-status-test:press! "i U")
  (check-equal? '("update-index" "--no-assume-unchanged" "--" "b.txt") (last-command))
  (options:unset! transient:default-level))

(test "the dispatch menu lists i Ignore"
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:press! "?")
  (let ([groups (cdr (transient-test:menu))])
    (check (member '("i" "Ignore") (apply append (map (lambda (g) (if (string? (car g)) (cdr g) g)) groups)))))
  (git-status-test:press! "C-g"))

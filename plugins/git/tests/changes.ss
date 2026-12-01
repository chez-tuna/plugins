(import (tuna) (test) (options) (diff) (git) (git-test repositories))

(define (repository name) (git:find-repository (git-test/repositories:path name)))

(git-test/repositories:sample! "repo")

(define repo (repository "repo"))

(test "git:diff parses git diff's output: the unstaged changes, or with --cached the staged ones"
  (check-equal? '(("a.py" modified 1) ("b.txt" modified 1) ("gone.txt" deleted 1))
    (map (lambda (f) (list (diff:file-path f) (diff:file-status f) (length (diff:file-hunks f)))) (git:diff repo '())))
  (check-equal? '("b.txt") (map diff:file-path (git:diff repo '("--cached")))))

(test "git:diff adds none of git:diff-arguments; a caller passes them"
  (options:set! git:diff-arguments '("-U0"))
  (let ([headings (lambda (arguments) (map (lambda (h) (utf8->string (diff:hunk-heading h))) (diff:file-hunks (car (git:diff repo arguments)))))])
    (check-equal? '("@@ -1,10 +1,10 @@") (headings '()))
    (check-equal? '("@@ -2 +2 @@ one" "@@ -9 +9 @@ eight") (headings (git:diff-arguments)))
    (options:unset! git:diff-arguments)))

(test "a textconv driver does not change the diff, which holds the file's bytes"
  (git-test/repositories:write-file! "repo/.gitattributes" "*.up diff=upper\n")
  (git-test/repositories:git! "repo" "config" "diff.upper.textconv" "tr a-z A-Z <")
  (git-test/repositories:write-file! "repo/t.up" "one\n")
  (git-test/repositories:git! "repo" "add" ".gitattributes" "t.up")
  (git-test/repositories:git! "repo" "commit" "-qm" "t")
  (git-test/repositories:write-file! "repo/t.up" "one\ntwo\n")
  (let ([t (find (lambda (f) (equal? (diff:file-path f) "t.up")) (git:diff repo '()))])
    (check-equal? '("one" "two")
      (map (lambda (l) (utf8->string (diff:line-bytes l))) (vector->list (diff:hunk-lines (car (diff:file-hunks t))))))))

(test "git:commits gives the commits of a range, newest first, at most count, each with its full ref names"
  (let ([commits (git:commits repo "HEAD" #f)])
    (check (for-all git:commit? commits))
    (check-equal? '(("t" ("refs/heads/main") 40) ("Second commit" () 40) ("First commit" ("refs/remotes/origin/main") 40))
      (map (lambda (c) (list (git:commit-subject c) (git:commit-refs c) (string-length (git:commit-name c)))) commits))
    (check (for-all (lambda (c) (string=? (git:commit-short-name c) (substring (git:commit-name c) 0 (string-length (git:commit-short-name c)))))
                    commits)))
  (check-equal? '("t" "Second commit") (map git:commit-subject (git:commits repo "@{upstream}.." 10)))
  (check-equal? '("t") (map git:commit-subject (git:commits repo "HEAD" 1)))
  (git-test/repositories:git! "repo" "tag" "v1" "HEAD~1")
  (check-equal? '("refs/tags/v1") (git:commit-refs (cadr (git:commits repo "HEAD" #f))))
  (git-test/repositories:git! "repo" "checkout" "-q" "--detach")
  (check-equal? '("HEAD" "refs/heads/main") (git:commit-refs (car (git:commits repo "HEAD" #f))))
  (git-test/repositories:git! "repo" "checkout" "-q" "main"))

(test "a commit carries its parents, author and committer with their times, and no signature unless a log reads it"
  (let ([commits (git:commits repo "HEAD" #f)])
    (check-equal? (map git:commit-name (cdr commits)) (map (lambda (c) (car (git:commit-parents c))) (list-head commits 2)))
    (check-equal? '() (git:commit-parents (car (reverse commits))))
    (check-equal? '("Tuna" "Tuna" #f) (let ([c (car commits)]) (list (git:commit-author c) (git:commit-committer c) (git:commit-signature c))))
    (check (for-all (lambda (c) (and (> (git:commit-author-time c) 1700000000) (> (git:commit-committer-time c) 1700000000))) commits))))

(test "git:stashes gives each stash's name, message and time, newest first"
  (check-equal? '() (git:stashes repo))
  (git-test/repositories:git! "repo" "stash" "-q")
  (git-test/repositories:git! "repo" "stash" "-q" "-u")
  (let ([head (git:commit-short-name (car (git:commits repo "HEAD" 1)))])
    (check-equal? (list (list "stash@{0}" (string-append "WIP on main: " head " t")) (list "stash@{1}" (string-append "WIP on main: " head " t")))
      (map (lambda (s) (list (git:stash-name s) (git:stash-subject s))) (git:stashes repo)))
    (check (for-all (lambda (s) (> (git:stash-time s) 1700000000)) (git:stashes repo)))))

(test "git:diff gives a conflicted file's unstaged changes as a combined diff"
  (git-test/repositories:conflict! "conflict")
  (check-equal? '(("f.txt" unmerged #t))
    (map (lambda (f) (list (diff:file-path f) (diff:file-status f) (diff:file-combined? f)))
         (git:diff (repository "conflict") '()))))

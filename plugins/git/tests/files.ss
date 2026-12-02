(import (tuna) (test) (test-runner) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(git-test/repositories:file-history! "repo")

(define repo (git:find-repository (git-test/repositories:path "repo")))

(define (text bytes) (and bytes (utf8->string bytes)))

(define (short revision) (let ([s (utf8->string (git! "repo" "rev-parse" "--short" revision))]) (substring s 0 (- (string-length s) 1))))

(define (full revision) (let ([s (utf8->string (git! "repo" "rev-parse" revision))]) (substring s 0 (- (string-length s) 1))))

(test "git:blob reads a file at a commit or in the index, and gives #f for a path the revision does not hold"
  (check-equal? "L1 ada\nL3 bob\nL4\nL5 bob\nL6\nL7\nL8\n" (text (git:blob repo "HEAD" "lib.py")))
  (check-equal? "L1 ada\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8\n" (text (git:blob repo "{index}" "lib.py")))
  (check-equal? "L1\nL2\nL3\nL4\nL5\nL6\n" (text (git:blob repo "HEAD~4" "old.py")))
  (check-equal? #f (git:blob repo "HEAD" "new.txt"))
  (check-equal? #f (git:blob repo "HEAD" "old.py")))

(test "git:working-text applies the path's filters, as the working tree holds the file; git:blob reads it raw"
  (git-test/repositories:write-file! "repo/id.txt" "$Id$\n")
  (git-test/repositories:write-file! "repo/.gitattributes" "id.txt ident\n")
  (git! "repo" "add" "id.txt" ".gitattributes")
  (check-equal? "$Id$\n" (text (git:blob repo "{index}" "id.txt")))
  (let ([filtered (text (git:working-text repo "{index}" "id.txt"))])
    (check (and (> (string-length filtered) 10) (string=? "$Id: " (substring filtered 0 5)))))
  (check-equal? #f (git:working-text repo "HEAD" "id.txt"))
  (git! "repo" "rm" "-q" "--cached" "id.txt" ".gitattributes")
  (git! "repo" "clean" "-q" "-f" "id.txt" ".gitattributes"))

(test "git:file-history gives each commit that changed a file, newest first, with its path there, across the rename"
  (check-equal? (list (cons (short "HEAD") "lib.py") (cons (short "HEAD~1") "lib.py") (cons (short "HEAD~2") "lib.py")
                      (cons (short "HEAD~3") "old.py") (cons (short "HEAD~4") "old.py"))
                (git:file-history repo "HEAD" "lib.py"))
  (check-equal? (list (cons (short "HEAD~1") "lib.py") (cons (short "HEAD~2") "lib.py"))
                (git:file-history repo "HEAD~1" "lib.py" 2)))

(test "git:blame of a revision gives its chunks in line order, merged by nothing, with each commit's details and previous version"
  (let* ([blame (git:blame repo "lib.py" '() "HEAD")] [chunks (git:blame-chunks blame)])
    (check-equal? (list (list (full "HEAD~2") 1 1 1) (list (full "HEAD~3") 3 2 1) (list (full "HEAD~4") 4 3 1)
                        (list (full "HEAD~1") 5 4 1) (list (full "HEAD~4") 6 5 1) (list (full "HEAD~3") 7 6 2))
                  (map (lambda (c) (list (git:blame-chunk-commit c) (git:blame-chunk-original-line c) (git:blame-chunk-final-line c)
                                         (git:blame-chunk-count c)))
                       chunks))
    (let ([bob (cadr chunks)])
      (check-equal? '("old.py" "old.py") (list (git:blame-chunk-path bob) (git:blame-chunk-previous-path bob)))
      (check-equal? (full "HEAD~4") (git:blame-chunk-previous-commit bob))
      (let ([commit (git:blame-commit-of blame bob)])
        (check-equal? (list "Bob" "Bob" "Bob edits line 3" 1770724800)
                      (list (git:blame-commit-author commit) (git:blame-commit-committer commit) (git:blame-commit-summary commit)
                            (git:blame-commit-committer-time commit)))))
    (check-equal? #f (git:blame-chunk-previous-commit (caddr chunks)))))

(test "git:blame of given bytes blames them as the file's contents: lines not in HEAD are the zero commit's"
  (let* ([blame (git:blame repo "lib.py" '("-w") (string->utf8 "L1 ada\nmine\nL3 bob\n"))]
         [chunks (git:blame-chunks blame)])
    (check-equal? (list git:zero-commit 2 1) (let ([c (cadr chunks)]) (list (git:blame-chunk-commit c) (git:blame-chunk-final-line c) (git:blame-chunk-count c))))
    (check-equal? (full "HEAD") (git:blame-chunk-previous-commit (cadr chunks)))))

(test "git:blame raises git:&failed when git fails, and logs the command"
  (check-raises git:failed-condition? (git:blame repo "nothing.py" '() "HEAD"))
  (check (member "blame" (git:command-arguments (car (last-pair (git:commands repo)))))))

(test "git:index-entry gives a path's mode and blob in the index, or #f"
  (let ([entry (git:index-entry repo "lib.py")])
    (check-equal? "100644" (car entry))
    (check-equal? (full ":lib.py") (cdr entry)))
  (check-equal? #f (git:index-entry repo "new.txt")))

(test "git:file-states-under gives the state of each path under a folder that is not up to date, folders git reports whole ending in /"
  (git-test/repositories:write-file! "repo/junk/a.log" "x\n")
  (git-test/repositories:write-file! "repo/.gitignore" "junk/\n")
  (git-test/repositories:write-file! "repo/later/b.txt" "b\n")
  (check-equal? '(("lib.py" . modified) (".gitignore" . untracked) ("later/" . untracked) ("new.txt" . untracked) ("junk/" . ignored))
                (git:file-states-under repo ""))
  (check-equal? '(("later/" . untracked)) (git:file-states-under repo "later"))
  (git! "repo" "add" "later/b.txt")
  (check-equal? '(("later/b.txt" . added)) (git:file-states-under repo "later"))
  (git! "repo" "rm" "-q" "--cached" "later/b.txt")
  (git! "repo" "clean" "-q" "-fdx" "later" "junk" ".gitignore"))

(test "git:tracked-files gives a revision's files, or the index's"
  (check-equal? '("lib.py" "other.txt") (git:tracked-files repo "HEAD"))
  (check-equal? '("old.py") (git:tracked-files repo "HEAD~4"))
  (git! "repo" "add" "new.txt")
  (check-equal? '("lib.py" "new.txt" "other.txt") (git:tracked-files repo "{index}"))
  (git! "repo" "rm" "-q" "-f" "--cached" "new.txt"))

(test "git:write-index! makes bytes the index's version of a path, keeping its mode, as one logged command; the working tree stays"
  (let ([before (length (git:commands repo))])
    (git:write-index! repo "lib.py" (string->utf8 "L1 ada\nindexed\n"))
    (check-equal? "L1 ada\nindexed\n" (text (git:blob repo "{index}" "lib.py")))
    (check-equal? (+ before 1) (length (git:commands repo)))
    (check-equal? "L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\n"
                  (call-with-input-file (git-test/repositories:path "repo/lib.py") get-string-all))
    (git:write-index! repo "lib.py" (string->utf8 "L1 ada\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8\n"))))

(test "git:write-index! adds a path the index does not hold, as a plain file"
  (git:write-index! repo "new.txt" (string->utf8 "staged fresh\n"))
  (check-equal? "100644" (car (git:index-entry repo "new.txt")))
  (check-equal? "staged fresh\n" (text (git:blob repo "{index}" "new.txt")))
  (git! "repo" "rm" "-q" "-f" "--cached" "new.txt"))

(import (tuna) (test) (diff) (git) (git-apply-test patches))

(test "lines and hunks of renamed, new and intent-to-add files"
  (check-equal? '(trials 46 failures ()) (git-apply-test/patches:run-edges! '(rename-two-hunks new-file-staged new-file-intent-to-add))))

(test "lines and hunks of deleted files, and of a file whose mode changed"
  (check-equal? '(trials 46 failures ()) (git-apply-test/patches:run-edges! '(deleted-unstaged deleted-staged mode-change))))

(test "staging one hunk of a file whose mode changed keeps the old mode"
  (let-values ([(d setup repo) (git-apply-test/patches:fresh-edge 'mode-change)])
    (let ([f (car (git:diff repo '()))])
      (git:apply repo (diff:hunks-patch f (list (car (diff:file-hunks f)))) '("--cached")))
    (check-equal? "100644 1567f14bd849f5b32f4393d226b06801cfa8a25b 0\tm.sh\n" (utf8->string (git:query repo '("ls-files" "-s"))))))

(test "a rename stays staged when a hunk of it is unstaged"
  (let-values ([(d setup repo) (git-apply-test/patches:fresh-edge 'rename-two-hunks)])
    (let ([f (car (git:diff repo '("--cached")))])
      (git:apply repo (diff:reverse-hunks-patch f (list (cadr (diff:file-hunks f)))) '("--reverse" "--cached")))
    (check-equal? "RM old.txt -> new.txt\n" (utf8->string (git:query repo '("status" "--short"))))))

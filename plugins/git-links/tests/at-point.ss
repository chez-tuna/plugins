(import (tuna) (test) (test-user) (ui) (buffers) (views) (layout) (git) (git-mode) (git-status) (git-diff) (git-links)
        (git-status-test) (git-test repositories) (git-links-test))

(define repo (git-links-test:repository! "proj"))

(define head (git-links-test:commit-of "proj" "HEAD"))

(define first (git-links-test:commit-of "proj" "HEAD~1"))

(define (browsed-after! keys)
  (test-user:take-page-calls!)
  (git-status-test:press! keys)
  (git-links-test:browsed))

(git-test/repositories:write-file! "proj/src/a.txt" (string-append (git-links-test:numbered 1 2) "TWO\n" (git-links-test:numbered 4 12)))

(git-status:show repo)

(git-status-test:settle!)

(test "C-c C-o on a commit row opens the commit's page; C-c C-w copies it and says it"
  (ui:show-section! (git-status-test:view) (git-status-test:section '(recent . #f)))
  (git-status-test:go-to-in! "Second" '(recent . #f))
  (check-equal? (list (string-append "https://github.com/ada/proj/commit/" head)) (browsed-after! "C-c C-o"))
  (git-status-test:take-said!)
  (git-status-test:press! "C-c C-w")
  (check-equal? (list (string-append "https://github.com/ada/proj/commit/" head) (list (string-append "https://github.com/ada/proj/commit/" head)))
                (list (git-links-test:copied) (git-status-test:take-said!))))

(test "git-links:copy-commit and browse-commit take the commit at point, and elsewhere ask for one, with C-u the remote too"
  (git-status-test:go-to-in! "Second" '(recent . #f))
  (git-status-test:press! "C-c g k")
  (check-equal? (string-append "https://github.com/ada/proj/commit/" head) (git-links-test:copied))
  (git-status-test:go-to-section! '(recent . #f))
  (git-status-test:answer! "HEAD~1")
  (check-equal? (list (string-append "https://github.com/ada/proj/commit/" first)) (browsed-after! "C-c g K"))
  (check-equal? '("Browse commit (default main): ") (git-status-test:take-asked!))
  (git-status-test:go-to-in! "Second" '(recent . #f))
  (git-status-test:answer! "fork")
  (git-status-test:press! "C-u C-c g k")
  (check-equal? (list '("Remote (default origin): ") (string-append "https://codeberg.org/bob/proj/commit/" head))
                (list (git-status-test:take-asked!) (git-links-test:copied))))

(test "C-c C-o on an unstaged file row or hunk opens the file as the branch has it, at the hunk's first new line"
  (git-status-test:show-files! '(unstaged . #f))
  (git-status-test:go-to-section! '(file . "src/a.txt") '(unstaged . #f))
  (check-equal? '("https://github.com/ada/proj/blob/main/src/a.txt") (browsed-after! "C-c C-o"))
  (git-status-test:go-to! "+TWO")
  (check-equal? '("https://github.com/ada/proj/blob/main/src/a.txt#L1") (browsed-after! "C-c C-o"))
  (git-status-test:press! "C-c C-w")
  (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L1" (git-links-test:copied)))

(test "elsewhere in a Git buffer C-c C-o says There is no thing at point that could be browsed, and C-c C-w There is no thing at point that we know how to copy"
  (git-status-test:go-to-section! '(unstaged . #f))
  (check-equal? '((git-mode:browse-thing "There is no thing at point that could be browsed")) (git-status-test:press-reporting! "C-c C-o"))
  (check-equal? '((git-mode:copy-thing "There is no thing at point that we know how to copy")) (git-status-test:press-reporting! "C-c C-w")))

(define (show-commit! revision)
  (layout:select! (layout:display-buffer (git-diff:show-revision repo revision '())))
  (git-status-test:settle!))

(test "in a commit buffer's headers C-c C-o opens the commit's page and C-c C-w copies it"
  (show-commit! "HEAD")
  (git-status-test:go-to-section! '(headers . #f))
  (check-equal? (list (string-append "https://github.com/ada/proj/commit/" head)) (browsed-after! "C-c C-o"))
  (git-status-test:press! "C-c C-w")
  (check-equal? (string-append "https://github.com/ada/proj/commit/" head) (git-links-test:copied)))

(test "in a commit buffer's message, a URL at point opens as git-mode's C-c C-o opens it"
  (git-status-test:go-to! "https://tuna.example/issue")
  (check-equal? '("https://tuna.example/issue/7") (browsed-after! "C-c C-o")))

(test "on a commit buffer's file row C-c C-o opens the file at that commit, and on a hunk at its first new line"
  (git-status-test:go-to-section! '(file . "src/a.txt"))
  (check-equal? (list (string-append "https://github.com/ada/proj/blob/" head "/src/a.txt")) (browsed-after! "C-c C-o"))
  (git-status-test:go-to! "+SEVEN")
  (check-equal? (list (string-append "https://github.com/ada/proj/blob/" head "/src/a.txt#L4")) (browsed-after! "C-c C-o"))
  (git-status-test:press! "C-c C-w")
  (check-equal? (string-append "https://github.com/ada/proj/blob/" head "/src/a.txt#L4") (git-links-test:copied)))

(test "a link from a commit buffer goes to the branch's remote, by the configured URL"
  (git-test/repositories:git! "proj" "config" "branch.main.remote" "fork")
  (show-commit! "HEAD~1")
  (git-status-test:go-to-section! '(headers . #f))
  (check-equal? (list (string-append "https://codeberg.org/bob/proj/commit/" first)) (browsed-after! "C-c C-o"))
  (git-test/repositories:git! "proj" "config" "branch.main.remote" "origin"))

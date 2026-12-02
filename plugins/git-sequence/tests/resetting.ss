(import (tuna) (test) (test-user) (test-runner) (options) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (git-commit)
        (git-sequence) (transient-test) (git-status-test) (git-sequence-test) (git-test repositories))

(define repo (git-sequence-test:repository!))

(define start (git-sequence-test:hash "HEAD"))

(define (head) (git-sequence-test:hash "HEAD"))

(define (asked) (git-status-test:take-asked!))

(define (fresh!)
  (git-sequence-test:reset-to! repo start)
  (git-status-test:go-to! "Head:"))

(test "X shows the reset menu: Reset, Reset this and Undo"
  (git-status-test:press! "X")
  (check-equal? '("Reset" ("Reset" ("b" "branch") ("f" "file"))
                  ("Reset this" ("m" "mixed    (HEAD and index)") ("s" "soft     (HEAD only)") ("h" "hard     (HEAD, index and worktree)")
                                ("k" "keep     (HEAD and index, keeping uncommitted)") ("i" "index    (only)") ("w" "worktree (only)"))
                  ("Undo" ("u" "Undo") ("U" "Redo")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "x asks Reset main to, by default the branch or commit at point, and resets --mixed; to HEAD~ it first keeps HEAD's message"
  (git-sequence-test:go-to-commit! "Edit x")
  (git-status-test:answer! "HEAD~")
  (git-status-test:take-said!)
  (let ([edit-x (git-sequence-test:hash "HEAD~")])
    (git-status-test:press! "x")
    (check-equal? (list (string-append "Reset main to (default " edit-x "): ")) (asked)))
  (check-equal? (git-sequence-test:hash (string-append start "~")) (head))
  (check-equal? " M x.txt\n" (git-status-test:short "repo"))
  (check-equal? "Polish x" (car (git-commit:messages)))
  (check (member "Message saved" (git-status-test:take-said!))))

(test "C-u x asks Hard reset main to and resets --hard, keeping no message"
  (fresh!)
  (git-sequence-test:write-and-stage!)
  (let ([messages (git-commit:messages)])
    (git-status-test:answer! "HEAD~")
    (git-status-test:press! "C-u x")
    (check-equal? '("Hard reset main to (default main): ") (asked))
    (check-equal? "" (git-status-test:short "repo"))
    (check-equal? messages (git-commit:messages))))

(test "X s, X h and X k reset --soft, --hard and --keep; no reset asks to confirm"
  (fresh!)
  (git-status-test:answer! "HEAD~")
  (git-status-test:press! "X s")
  (check-equal? '("Soft reset main to (default main): ") (asked))
  (check-equal? "M  x.txt\n" (git-status-test:short "repo"))
  (fresh!)
  (git-status-test:answer! "HEAD~")
  (git-status-test:press! "X h")
  (check-equal? '("Hard reset main to (default main): ") (asked))
  (check-equal? "" (git-status-test:short "repo"))
  (fresh!)
  (git-test/repositories:write-file! "repo/f.txt" "a\nB2\nc\nlocal\n")
  (git-status-test:answer! "HEAD~")
  (git-status-test:press! "X k")
  (check-equal? '("Reset main to (default main): ") (asked))
  (check-equal? " M f.txt\n" (git-status-test:short "repo"))
  (check-equal? "x1\nx2\n" (git-sequence-test:file "x.txt")))

(test "X i resets the index to a revision; X w writes a revision's files into the working tree, HEAD and index kept"
  (fresh!)
  (git-status-test:answer! "HEAD~2")
  (git-status-test:press! "X i")
  (check-equal? '("Reset index to (default main): ") (asked))
  (check-equal? (string-append "MM x.txt\n") (git-status-test:short "repo"))
  (fresh!)
  (git-status-test:answer! "other")
  (git-status-test:press! "X w")
  (check-equal? start (head))
  (check-equal? " M f.txt\n M g.txt\n" (git-status-test:short "repo"))
  (check-equal? "a\nB1\nc\n" (git-sequence-test:file "f.txt")))

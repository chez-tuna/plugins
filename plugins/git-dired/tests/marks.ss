(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (options) (dired) (git)
        (git-mode) (git-log) (git-dired) (transient-test) (git-status-test) (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(git-test/repositories:write-file! "repo/.gitignore" "build/\n")
(git-test/repositories:write-file! "repo/build/out.o" "x\n")
(git-test/repositories:write-file! "repo/src/a.txt" "a\n")
(git-test/repositories:write-file! "repo/src/b.txt" "b\n")
(git-test/repositories:git! "repo" "add" "src/a.txt" "src/b.txt")
(git-test/repositories:git! "repo" "commit" "-qm" "src")
(git-test/repositories:write-file! "repo/src/b.txt" "b changed\n")

(define listing (dired:visit (git-test/repositories:path "repo")))

(layout:switch-to-buffer listing)

;; Each entry with a state as its name, face and letter, once git has
;; answered for the listing's last read.
(define (drawn-marks)
  (test-user:settle)
  (let ([e (git-status-test:drawn)])
    (map (lambda (name) (test-user:element-attribute name "data-face"))
         (filter (lambda (f) (let ([face (test-user:element-attribute f "data-face")]) (and face (string=? "git-dired." (substring face 0 (min 10 (string-length face)))))))
                 (test-user:elements-with e "data-face")))))

(define (letters)
  (map (lambda (e) (test-user:element-attribute e "data-git-dired-letter"))
       (test-user:elements-with (git-status-test:drawn) "data-git-dired-letter")))

(define (marked)
  (git-status-test:settle!)
  (test-runner:wait-until (lambda () (pair? (drawn-marks))))
  (drawn-marks))

(test "a listing of the repository's root colours each entry by its state and letters it as VS Code does; a folder holding a change takes its colour; an ignored folder is dimmed"
  (check-equal? '("git-dired.untracked" "git-dired.ignored" "git-dired.modified" "git-dired.untracked" "git-dired.modified") (marked))
  (check-equal? '("U" "I" "M" "U" "M") (letters)))

(test "a git command marks the listing again: an added file is A"
  (git-test/repositories:git! "repo" "add" "new.txt")
  (git-mode:run repo '("add" "--" "lib.py"))
  (git-status-test:settle!)
  (test-runner:wait-until (lambda () (member "A" (letters)))))

(test "C-c M-g in a listing shows its menu; s stages the file at point, u unstages it"
  (git-status-test:press! "C-c M-g")
  (check-equal? '("File" ("File actions" ("s" "Stage") ("u" "Unstage")) ("Inspect" ("l" "Log")) ("Navigate" ("g" "Goto status") ("G" "Goto magit")))
                (transient-test:menu))
  (git-status-test:press! "C-g")
  (views:set-point! (layout:selected-view) (+ 1 (document:node-start (find (lambda (e) (string=? "src" (path-last (dired:entry-path e)))) (dired:entries listing)))))
  (git-status-test:press! "C-c M-g")
  (git-status-test:press! "s")
  (check-equal? "M  src/b.txt\n" (git-status-test:short "repo" "src"))
  (git-status-test:press! "C-c M-g")
  (git-status-test:press! "u")
  (check-equal? " M src/b.txt\n" (git-status-test:short "repo" "src")))

(test "l logs the listing's folder when nothing is marked"
  (git-status-test:press! "C-c M-g")
  (git-status-test:press! "l")
  (check (string=? "*git-log: repo*<" (substring (git-file-test:shown) 0 16))))

(test "with git-dired:mode off in a listing, no marks"
  (layout:switch-to-buffer listing)
  (buffers:with-buffer listing (options:set-local! git-dired:mode #f))
  (git-status-test:settle!)
  (test-runner:wait-until (lambda () (null? (drawn-marks)))))

(test "a listing outside any repository is not marked, by the time a listing inside one is"
  (let ([outside (dired:visit (getenv "HOME"))])
    (layout:switch-to-buffer outside)
    (let ([inside (dired:visit (git-test/repositories:path "repo/src"))])
      (buffers:with-buffer inside (options:set-local! git-dired:mode #t))
      (layout:switch-to-buffer inside)
      (test-runner:wait-until (lambda () (pair? (letters))))
      (layout:switch-to-buffer outside)
      (test-user:settle)
      (check-equal? '() (letters)))))

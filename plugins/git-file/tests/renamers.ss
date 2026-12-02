(import (tuna) (test) (options) (buffers) (layout) (files) (dired) (git-file) (git-status-test) (git-test repositories)
        (git-file-test) (dired-test))

(define git! git-test/repositories:git!)

(define write-file! git-test/repositories:write-file!)

(define (path name) (git-test/repositories:path name))

(git! "" "init" "-q" "-b" "main" "vc")
(write-file! "vc/a.txt" "a\n")
(write-file! "vc/src/deep/s.txt" "s\n")
(git! "vc" "add" "-A")
(git! "vc" "commit" "-qm" "Base")
(write-file! "vc/fixed.patch" "patch\n")
(write-file! "vc/src/u.txt" "untracked\n")
(write-file! "vc/loose/l.txt" "loose\n")
(git! "" "init" "-q" "-b" "main" "other")
(git-test/repositories:conflict! "conf")

(options:set! dired:rename-through-version-control? #t)

(define (listing! folder) (layout:switch-to-buffer (dired:visit (path folder))))

(define (rename! name . answers)
  (dired-test:goto! name)
  (apply git-status-test:answer! answers)
  (git-status-test:press! "R")
  (list (git-status-test:take-asked!) (git-status-test:take-said!)))

(define (status folder . paths) (apply git-status-test:short folder paths))

(listing! "vc")

(test "R on a tracked, unmodified file moves it with git mv, so git records a rename, and its buffer follows"
  (let ([a (files:visit (path "vc/a.txt"))])
    (check-equal? '(("Rename a.txt to: ") ("Moved 1 file")) (rename! "a.txt" "~/vc/c.txt"))
    (check-equal? (list "R  a.txt -> c.txt\n" (path "vc/c.txt")) (list (status "vc" "a.txt" "c.txt") (files:path a)))
    (git! "vc" "commit" "-qm" "Rename")))

(test "R on a tracked file whose buffer is modified is refused, and nothing moves"
  (let ([c (files:visit (path "vc/c.txt"))])
    (buffers:replace! c 1 1 "x")
    (check-equal? '(("Rename c.txt to: ") ("1 of 1 file failed: Cannot move c.txt: Save c.txt before moving it"))
      (rename! "c.txt" "~/vc/d.txt"))
    (check-equal? (list "" #t (path "vc/c.txt")) (list (status "vc" "c.txt" "d.txt") (file-exists? (path "vc/c.txt")) (files:path c)))
    (buffers:kill! c)))

(test "R on an untracked file renames it plainly"
  (check-equal? '(("Rename fixed.patch to: ") ("Moved 1 file")) (rename! "fixed.patch" "~/vc/fixed2.patch"))
  (check-equal? "?? fixed2.patch\n" (status "vc" "fixed.patch" "fixed2.patch")))

(test "R of a tracked file into another repository renames it plainly, so neither repository records a rename"
  (check-equal? '(("Rename c.txt to: ") ("Moved 1 file")) (rename! "c.txt" "~/other/c.txt"))
  (check-equal? (list " D c.txt\n" "?? c.txt\n") (list (status "vc" "c.txt") (status "other")))
  (git! "vc" "checkout" "-q" "--" "c.txt"))

(test "R on a folder holding tracked files moves it with git mv: its tracked files are staged as renames, its untracked ones go with it"
  (check-equal? '(("Rename src to: ") ("Moved 1 file")) (rename! "src" "~/vc/lib2"))
  (check-equal? "R  src/deep/s.txt -> lib2/deep/s.txt\n?? lib2/u.txt\n" (status "vc" "src" "lib2"))
  (git! "vc" "commit" "-qm" "Move src"))

(test "R on a folder holding no tracked file renames it plainly"
  (check-equal? '(("Rename loose to: ") ("Moved 1 file")) (rename! "loose" "~/vc/loose2"))
  (check-equal? "?? loose2/\n" (status "vc" "loose" "loose2")))

(test "R onto an existing untracked file asks Overwrite first; n leaves it, y replaces it with git mv -f"
  (write-file! "vc/precious.txt" "precious\n")
  (git-status-test:press! "g")
  (check-equal? '(("Rename c.txt to: " "Overwrite ~/vc/precious.txt? ") ("Moved 0 files; declined c.txt"))
    (rename! "c.txt" "~/vc/precious.txt" #f))
  (check-equal? "precious\n" (git-status-test:read-file "vc/precious.txt"))
  (check-equal? '(("Rename c.txt to: " "Overwrite ~/vc/precious.txt? ") ("Moved 1 file")) (rename! "c.txt" "~/vc/precious.txt" #t))
  (check-equal? (list "R  c.txt -> precious.txt\n" "a\n")
    (list (status "vc" "c.txt" "precious.txt") (git-status-test:read-file "vc/precious.txt"))))

(test "R onto a folder of the file's name asks Overwrite, then is refused as a plain rename is, and nothing moves"
  (write-file! "vc/a3.txt" "a3\n")
  (git! "vc" "add" "a3.txt")
  (git! "vc" "commit" "-qm" "a3")
  (git-test/repositories:run! "" "mkdir" "-p" "vc/into/a3.txt")
  (git-status-test:press! "g")
  (let ([said (rename! "a3.txt" "~/vc/into/" #t)])
    (check-equal? '("Rename a3.txt to: " "Overwrite ~/vc/into/a3.txt? ") (car said))
    (check-equal? '("1 of 1 file failed: Cannot move a3.txt: failed for ~/vc/a3.txt: is a directory") (cadr said)))
  (check-equal? (list "" #t #t) (list (status "vc" "a3.txt" "into") (file-exists? (path "vc/a3.txt")) (file-directory? (path "vc/into/a3.txt")))))

(test "R of a tracked folder onto an empty folder of its name, after Overwrite, replaces it with git mv: the folder is not put inside"
  (git-test/repositories:run! "" "mkdir" "-p" "vc/into/lib2")
  (git-status-test:press! "g")
  (check-equal? '(("Rename lib2 to: " "Overwrite ~/vc/into/lib2? ") ("Moved 1 file")) (rename! "lib2" "~/vc/into/" #t))
  (check-equal? "R  lib2/deep/s.txt -> into/lib2/deep/s.txt\n?? into/lib2/u.txt\n" (status "vc" "lib2" "into"))
  (git! "vc" "commit" "-qm" "Into"))

(test ", r of a tracked file to another repository moves it plainly, leaving a deletion, where Magit's git mv is refused"
  (write-file! "vc/r.txt" "r\n")
  (git! "vc" "add" "r.txt")
  (git! "vc" "commit" "-qm" "r")
  (let ([b (files:visit (path "vc/r.txt"))])
    (layout:switch-to-buffer b)
    (git-status-test:answer! "r.txt" (path "other/r.txt"))
    (git-file-test:menu! ", r")
    (check-equal? '("Rename file (default r.txt): " "Move r.txt to destination: ") (git-status-test:take-asked!))
    (check-equal? (list " D r.txt\n" "?? r.txt\n" (path "other/r.txt"))
      (list (status "vc" "r.txt") (status "other" "r.txt") (files:path b)))))

(test "R on an unmerged file is refused with Please update files before moving them"
  (listing! "conf")
  (check-equal? '(("Rename f.txt to: ") ("1 of 1 file failed: Cannot move f.txt: Please update files before moving them"))
    (rename! "f.txt" "~/conf/g.txt"))
  (check-equal? "UU f.txt\n" (status "conf")))

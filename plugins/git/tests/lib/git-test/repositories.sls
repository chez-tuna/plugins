#!tuna
(import (processes))

(define (path name) (string-append (getenv "HOME") "/" name))

;; A test's home has no git configuration, and git commits only with a
;; name and an address.
(define %identity
  '(("GIT_AUTHOR_NAME" . "Tuna") ("GIT_AUTHOR_EMAIL" . "tuna@example.org")
    ("GIT_COMMITTER_NAME" . "Tuna") ("GIT_COMMITTER_EMAIL" . "tuna@example.org")))

(define (run! folder program . arguments)
  (let-values ([(status output errors)
                (processes:run program arguments #f (processes:options [directory (path folder)] [environment %identity]))])
    (unless (eqv? status 0)
      (error 'git-test/repositories:run! (utf8->string output) (cons program arguments)))
    output))

(define (git! folder . arguments) (apply run! folder "git" arguments))

(define (write-file! name text)
  (run! "" "mkdir" "-p" (path-parent (path name)))
  (call-with-output-file (path name) (lambda (p) (put-string p text)) 'replace))

;; Chez writes every file name as UTF-8, so a name that is not is made
;; by printf from its octal escapes, such as "caf\\351.txt".
(define (write-escaped-file! folder escaped-name)
  (run! folder "sh" "-c" "printf x > \"$(printf \"$1\")\"" "sh" escaped-name))

(define (any-bytes-names?)
  (let-values ([(status output errors)
                (processes:run "sh" (list "-c" "printf x > \"$(printf \"$1\")\" && rm \"$(printf \"$1\")\"" "sh"
                                      (string-append (getenv "TMPDIR") "/raw\\351"))
                  #f)])
    (eqv? status 0)))

(define (sample! name)
  (let ([origin (string-append "origin-" name ".git")] [file (lambda (f) (string-append name "/" f))])
    (git! "" "init" "-q" "--bare" "-b" "main" origin)
    (git! "" "init" "-q" "-b" "main" name)
    (write-file! (file "a.py") "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\nten\n")
    (write-file! (file "b.txt") "alpha\nbeta\n")
    (write-file! (file "gone.txt") "gone\n")
    (git! name "add" "-A")
    (git! name "commit" "-qm" "First commit")
    (git! name "remote" "add" "origin" (string-append "../" origin))
    (git! name "push" "-q" "-u" "origin" "main")
    (write-file! (file "b.txt") "alpha\nbeta\ngamma\n")
    (git! name "commit" "-qam" "Second commit")
    (write-file! (file "a.py") "one\nTWO\nthree\nfour\nfive\nsix\nseven\neight\nNINE\nten\n")
    (write-file! (file "b.txt") "alpha\nBETA\ngamma\n")
    (git! name "add" "b.txt")
    (write-file! (file "b.txt") "alpha\nBETA\ngamma\ndelta\n")
    (delete-file (path (file "gone.txt")))
    (write-file! (file "new.txt") "new\n")))

(define (conflict! name)
  (let ([file (string-append name "/f.txt")])
    (git! "" "init" "-q" "-b" "main" name)
    (write-file! file "base\n")
    (git! name "add" "f.txt")
    (git! name "commit" "-qm" "base")
    (git! name "checkout" "-q" "-b" "other")
    (write-file! file "other\n")
    (git! name "commit" "-qam" "other")
    (git! name "checkout" "-q" "main")
    (write-file! file "mine\n")
    (git! name "commit" "-qam" "mine")
    ;; git merge exits 1 when it leaves a conflict.
    (let-values ([(status output errors)
                  (processes:run "git" '("merge" "-q" "other") #f
                    (processes:options [directory (path name)] [environment %identity]))])
      (unless (eqv? status 1)
        (error 'git-test/repositories:conflict! (utf8->string output))))))

;; History for logs, made beside the repository's work tree so main and
;; its changes stay as they are: feature, three commits off main with a
;; rename, its upstream origin/feature one commit behind; develop, one
;; commit off main and a merge of feature; long, COUNT commits off the
;; first. Dates are fixed, so ages and orders do not depend on the clock.
(define (history! name count)
  (run! name "sh" "-c"
        (string-append
          "set -e\n"
          "wt=\"$PWD/../" name "-history\"\n"
          "git worktree add -q \"$wt\" -b feature main\n"
          "cd \"$wt\"\n"
          "day() { export GIT_AUTHOR_DATE=\"2026-0$1T12:00:00+0000\" GIT_COMMITTER_DATE=\"2026-0$1T12:00:00+0000\"; }\n"
          "day 6-01; printf 'f1\\n' > f.txt; git add f.txt; git commit -qm 'Feature one'\n"
          "day 6-02; printf 'f2\\n' >> f.txt; git commit -qam 'Feature two'\n"
          "git push -q origin feature 2>/dev/null\n"
          "git branch -q --set-upstream-to=origin/feature feature\n"
          "day 6-03; git mv f.txt feature.txt; git commit -qm 'Rename f.txt to feature.txt'\n"
          "git checkout -q -b develop main\n"
          "day 6-04; printf 'd\\n' > d.txt; git add d.txt; git commit -qm 'Develop work'\n"
          "day 6-05; git merge -q --no-ff -m \"Merge branch 'feature' into develop\" feature\n"
          "first=$(git rev-list --max-parents=0 HEAD)\n"
          "tree=$(git rev-parse \"$first^{tree}\")\n"
          "c=$first; i=1\n"
          "while [ $i -le " (number->string count) " ]; do\n"
          "  c=$(GIT_AUTHOR_DATE=\"@$((1767225600 + i)) +0000\" GIT_COMMITTER_DATE=\"@$((1767225600 + i)) +0000\" git commit-tree \"$tree\" -p \"$c\" -m \"Long $i\")\n"
          "  i=$((i + 1))\n"
          "done\n"
          "git branch long \"$c\"\n"
          "git checkout -q --detach\n"
          "cd -\n"
          "git worktree remove --force \"$wt\"\n")))

;; A file's history by two authors with a rename, then staged and
;; unstaged changes, at fixed dates:
;;   Ada, 2026-01-10, "Add old.py": old.py L1 to L6
;;   Bob, 2026-02-10, "Bob edits line 3": L3 bob, and L7, L8 added
;;   Ada, 2026-03-10, "Rename old.py to lib.py": L1 ada
;;   Bob, 2026-04-10, "Bob edits line 5": L5 bob, and other.txt; pushed
;;   Ada, 2026-05-10, "Ada drops line 2"
;;   staged L4 staged; unstaged L1 work, new after L6, L8 dropped; new.txt
(define (file-history! name)
  (let ([origin (string-append "origin-" name ".git")])
    (git! "" "init" "-q" "--bare" "-b" "main" origin)
    (git! "" "init" "-q" "-b" "main" name)
    (git! name "remote" "add" "origin" (string-append "../" origin))
    (run! name "sh" "-c"
          (string-append
            "set -e\n"
            "as() { export GIT_AUTHOR_NAME=\"$1\" GIT_AUTHOR_EMAIL=\"$1@example.com\" GIT_COMMITTER_NAME=\"$1\" "
            "GIT_COMMITTER_EMAIL=\"$1@example.com\" GIT_AUTHOR_DATE=\"$2T12:00:00+0000\" GIT_COMMITTER_DATE=\"$2T12:00:00+0000\"; }\n"
            "as Ada 2026-01-10\n"
            "printf 'L1\\nL2\\nL3\\nL4\\nL5\\nL6\\n' > old.py\n"
            "git add old.py; git commit -qm 'Add old.py'\n"
            "as Bob 2026-02-10\n"
            "printf 'L1\\nL2\\nL3 bob\\nL4\\nL5\\nL6\\nL7\\nL8\\n' > old.py\n"
            "git commit -qam 'Bob edits line 3'\n"
            "as Ada 2026-03-10\n"
            "git mv old.py lib.py\n"
            "printf 'L1 ada\\nL2\\nL3 bob\\nL4\\nL5\\nL6\\nL7\\nL8\\n' > lib.py\n"
            "git commit -qam 'Rename old.py to lib.py'\n"
            "as Bob 2026-04-10\n"
            "printf 'L1 ada\\nL2\\nL3 bob\\nL4\\nL5 bob\\nL6\\nL7\\nL8\\n' > lib.py\n"
            "printf 'other\\n' > other.txt\n"
            "git add other.txt; git commit -qam 'Bob edits line 5'\n"
            "git push -q -u origin main 2>/dev/null\n"
            "as Ada 2026-05-10\n"
            "printf 'L1 ada\\nL3 bob\\nL4\\nL5 bob\\nL6\\nL7\\nL8\\n' > lib.py\n"
            "git commit -qam 'Ada drops line 2'\n"
            "printf 'L1 ada\\nL3 bob\\nL4 staged\\nL5 bob\\nL6\\nL7\\nL8\\n' > lib.py\n"
            "git add lib.py\n"
            "printf 'L1 work\\nL3 bob\\nL4 staged\\nL5 bob\\nL6\\nnew\\nL7\\n' > lib.py\n"
            "printf 'fresh\\n' > new.txt\n"))))

;; History for rewriting, at a fixed date so hashes repeat, origin/main
;; at Base, so every commit on main is unpushed:
;;   Base     f.txt a b c; g.txt 1 to 6
;;   other    f.txt line 2 B1; g.txt lines 2 and 5 two-other, five-other
;;   clean    adds h.txt
;;   main     "Mine" f.txt line 2 B2; "Mine g" g.txt lines 2 and 5
;;            two-mine, five-mine; then "Add x", "Edit x", "Polish x"
(define (rewriting! name)
  (let ([origin (string-append "origin-" name ".git")])
    (git! "" "init" "-q" "--bare" "-b" "main" origin)
    (git! "" "init" "-q" "-b" "main" name)
    (git! name "config" "user.name" "Tuna")
    (git! name "config" "user.email" "tuna@example.org")
    (git! name "remote" "add" "origin" (string-append "../" origin))
    (run! name "sh" "-c"
          (string-append
            "set -e\n"
            "export GIT_AUTHOR_DATE=2026-01-01T12:00:00Z GIT_COMMITTER_DATE=2026-01-01T12:00:00Z\n"
            "printf 'a\\nb\\nc\\n' > f.txt\n"
            "printf '1\\n2\\n3\\n4\\n5\\n6\\n' > g.txt\n"
            "git add . && git commit -qm Base\n"
            "git push -q -u origin main 2>/dev/null\n"
            "git checkout -qb other\n"
            "printf 'a\\nB1\\nc\\n' > f.txt\n"
            "printf '1\\ntwo-other\\n3\\n4\\nfive-other\\n6\\n' > g.txt\n"
            "git commit -qam Other\n"
            "git checkout -q main\n"
            "git checkout -qb clean\n"
            "printf 'h\\n' > h.txt; git add h.txt; git commit -qm Clean\n"
            "git checkout -q main\n"
            "printf 'a\\nB2\\nc\\n' > f.txt\n"
            "git commit -qam Mine\n"
            "printf '1\\ntwo-mine\\n3\\n4\\nfive-mine\\n6\\n' > g.txt\n"
            "git commit -qam 'Mine g'\n"
            "printf 'x1\\n' > x.txt; git add x.txt; git commit -qm 'Add x'\n"
            "printf 'x1\\nx2\\n' > x.txt; git commit -qam 'Edit x'\n"
            "printf 'x1\\nx2\\nx3\\n' > x.txt; git commit -qam 'Polish x'\n"))))

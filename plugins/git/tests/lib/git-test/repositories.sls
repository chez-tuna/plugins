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

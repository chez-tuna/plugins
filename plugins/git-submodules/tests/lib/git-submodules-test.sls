#!tuna
(import (options) (ask) (ui) (git) (git-mode) (git-status) (git-status-test) (git-test repositories))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (out . arguments) (utf8->string (apply git! arguments)))

(define (trimmed s) (if (and (> (string-length s) 0) (char=? (string-ref s (- (string-length s) 1)) #\newline)) (substring s 0 (- (string-length s) 1)) s))

(define (path name) (git-status-test:path name))

(define (repository!)
  (git-test/repositories:run! "" "sh" "-c"
    (string-append
      "set -e\n"
      "export GIT_AUTHOR_DATE=2026-01-01T12:00:00Z GIT_COMMITTER_DATE=2026-01-01T12:00:00Z\n"
      "git config --global protocol.file.allow always\n"
      "git config --global user.name Tuna\n"
      "git config --global user.email tuna@example.org\n"
      "for l in lib lib2; do git init -q -b main $l; (cd $l && echo $l > $l.txt && git add . && git commit -qm $l); done\n"
      "git init -q -b main repo\n"
      "cd repo\n"
      "echo a > a.txt; git add a.txt\n"
      "git submodule -q add \"$HOME/lib\" lib 2>/dev/null\n"
      "git submodule -q add \"$HOME/lib2\" lib2 2>/dev/null\n"
      "git commit -qm Base\n"))
  (let ([repo (git:find-repository (path "repo"))])
    (git-status:show repo)
    (git-status-test:settle!)
    repo))

(define (populated? module) (file-exists? (path (string-append "repo/" module "/.git"))))

(define (refresh! repo)
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(define (git-in folder . arguments) (apply git-test/repositories:git! folder arguments))

(define (last-command repo) (git:command-arguments (car (reverse (git:commands repo)))))

(define (commands-since repo n) (map git:command-arguments (list-tail (git:commands repo) n)))

(define (command-count repo) (length (git:commands repo)))

(define (back! repo)
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Head:"))

(define (show-modules! repo)
  (refresh! repo)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(modules . #f)))
  (ui:show-section! (git-status-test:view) (git-status-test:section '(modules-overview . #f) '(modules . #f)))
  (git-status-test:settle!))

(options:set! ask:choice-reader git-status-test:choice-answer)
(options:set! ask:multiple-choice-reader git-status-test:multiple-choice-answer)

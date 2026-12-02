#!tuna
(import (options) (ask) (git) (git-status) (git-status-test) (git-test repositories))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (out . arguments) (utf8->string (apply git! arguments)))

(define (trimmed s) (if (and (> (string-length s) 0) (char=? (string-ref s (- (string-length s) 1)) #\newline)) (substring s 0 (- (string-length s) 1)) s))

(define (hash r) (trimmed (out "rev-parse" r)))

(define (short-hash r) (trimmed (out "rev-parse" "--short" r)))

(define (repository!)
  (git-test/repositories:run! "" "sh" "-c"
    (string-append
      "set -e\n"
      "export GIT_AUTHOR_DATE=2026-01-01T12:00:00Z GIT_COMMITTER_DATE=2026-01-01T12:00:00Z\n"
      "git init -q -b main repo\n"
      "cd repo\n"
      "git config user.name Tuna\n"
      "git config user.email tuna@example.org\n"
      "printf '1\\n2\\n3\\n' > a.txt; git add a.txt; git commit -qm Base\n"
      "printf '1\\ntwo\\n3\\n' > a.txt; git commit -qam Two\n"
      "printf '1\\ntwo\\nthree\\n' > a.txt; git commit -qam Three\n"
      "printf 'b\\n' > b.txt; git add b.txt; git commit -qm Four\n"
      "printf 'c\\n' > c.txt; git add c.txt; git commit -qm Five\n"))
  (let ([repo (git:find-repository (git-status-test:path "repo"))])
    (git-status:show repo)
    (git-status-test:settle!)
    repo))

(define (output) (git-status-test:read-file "repo/.git/BISECT_CMD_OUTPUT"))

(define (bisecting?) (file-exists? (git-status-test:path "repo/.git/BISECT_LOG")))

(define (reset! repo)
  (git! "bisect" "reset")
  (git! "reset" "-q" "--hard" "main")
  (git-mode-refresh! repo))

(define (git-mode-refresh! repo)
  (git-status:show repo)
  (git-status-test:settle!))

(options:set! ask:choice-reader git-status-test:choice-answer)
(options:set! ask:multiple-choice-reader git-status-test:multiple-choice-answer)

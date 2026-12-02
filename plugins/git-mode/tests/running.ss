(import (tuna) (test) (test-user) (test-runner) (options) (commands) (buffers) (views) (layout) (layout-split) (editing) (files) (runs) (ui)
        (git) (git-mode) (git-status) (git-commit) (transient-test) (git-status-test) (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(define status-view (git-status-test:view))

(define %lines '())

(define %asked '())

(define (answer-line! . lines) (set! %lines (append %lines lines)))

(define (take-asked!) (let ([a (reverse %asked)]) (set! %asked '()) a))

(options:set! ask:line-with-history-reader
  (lambda (question initial history)
    (set! %asked (cons (list question initial (eq? history git-mode:command-history)) %asked))
    (let ([line (car %lines)]) (set! %lines (cdr %lines)) line)))

(options:set! runs:shell '("/bin/sh" "-c"))

(define (last-command) (car (reverse (git:commands repo))))

(define (back-to-status!)
  (git-status-test:press! "q")
  (layout:select! status-view)
  (git-status-test:take-said!))

(git-test/repositories:write-file! "repo/src/t.txt" "t\n")

(test "! shows the run menu: git subcommands and shell commands, each in the root or the working folder"
  (git-status-test:press! "!")
  (check-equal? '("Run" ("Run git subcommand" ("!" "in repository root") ("p" "in working directory"))
                  ("Run shell command" ("s" "in repository root") ("S" "in working directory")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "! ! asks the line in the root, git filled in and the command history offered, runs it in the user's shell, shows the log selected at its row, and says Git finished"
  (options:set! runs:shell '("env" "SHELL_RAN=yes" "/bin/sh" "-c"))
  (answer-line! "git log -1 --format=%s; echo $SHELL_RAN $GIT_PAGER")
  (git-status-test:press! "! !")
  (options:set! runs:shell '("/bin/sh" "-c"))
  (check-equal? '(("Async shell command in ~/repo/: " "git " #t)) (take-asked!))
  (check-equal? '("git log -1 --format=%s; echo $SHELL_RAN $GIT_PAGER" "" ())
                (let ([c (last-command)]) (list (git:command-line c) (git:command-folder c) (git:command-arguments c))))
  (check-equal? '("*git-commands: repo*" "  0 git log -1 --format=%s; echo $SHELL_RAN $GIT_PAGER")
                (list (git-status-test:shown-buffer) (git-status-test:point-line)))
  (check-equal? "long\nyes cat\n" (git:command-output (last-command)))
  (check-equal? '("Git finished") (git-status-test:take-said!))
  (back-to-status!))

(test "while a line runs the status line shows it; one that fails says Git error"
  (answer-line! "until [ -e go ]; do sleep 0.05; done; echo done")
  (test-user:press! "! !")
  (test-runner:wait-until (lambda () (git:running repo)))
  (check-equal? "until [ -e go ]; do sleep 0.05; done; echo done…" (git-mode:show-running status-view))
  (git-test/repositories:write-file! "repo/go" "")
  (git-status-test:settle!)
  (check-equal? 0 (git:command-exit (last-command)))
  (back-to-status!)
  (answer-line! "git checkout nowhere")
  (git-status-test:press! "! !")
  (check-equal? '("Git error: pathspec 'nowhere' did not match any file(s) known to git [Type $ for details]") (git-status-test:take-said!))
  (take-asked!)
  (back-to-status!))

(define (in-file! command prefix)
  (layout:switch-to-buffer (files:visit (git-status-test:path "repo/src/t.txt")))
  (parameterize ([commands:prefix-argument prefix])
    (views:call-with-view (git-status-test:view) (lambda () (commands:run command))))
  (git-status-test:settle!))

(test "! p, : and Q in a Git buffer run in its folder, the root"
  (for-each
    (lambda (keys)
      (answer-line! "git rev-parse --show-prefix")
      (git-status-test:press! keys)
      (check-equal? '(("Async shell command in ~/repo/: " "git " #t)) (take-asked!))
      (check-equal? '("" "\n") (list (git:command-folder (last-command)) (git:command-output (last-command))))
      (check-equal? "  0 git rev-parse --show-prefix" (git-status-test:point-line))
      (back-to-status!))
    '("! p" ":" "Q")))

(test "git-mode:run-command in a file's buffer runs in its folder, the log row showing it before the line; with C-u the question names the root, where the line runs"
  (answer-line! "git rev-parse --show-prefix")
  (in-file! git-mode:run-command #f)
  (check-equal? '(("Async shell command in ~/repo/src/: " "git " #t)) (take-asked!))
  (check-equal? '("src/" "src/\n") (list (git:command-folder (last-command)) (git:command-output (last-command))))
  (check-equal? "  0 src/ git rev-parse --show-prefix" (git-status-test:point-line))
  (git-status-test:press! "q")
  (answer-line! "git rev-parse --show-prefix")
  (in-file! git-mode:run-command '(4))
  (check-equal? '(("Async shell command in ~/repo/: " "git " #t)) (take-asked!))
  (check-equal? '("" "\n") (list (git:command-folder (last-command)) (git:command-output (last-command))))
  (git-status-test:press! "q"))

(test "! s and ! S ask with nothing filled in and run a shell command, in the root and in the current buffer's folder"
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (answer-line! "pwd")
  (git-status-test:press! "! s")
  (check-equal? (list (list "Async shell command in ~/repo/: " #f #t) (string-append (git-status-test:path "repo") "\n"))
                (list (car (take-asked!)) (git:command-output (last-command))))
  (git-status-test:press! "q")
  (answer-line! "pwd")
  (in-file! git-mode:run-shell-command #f)
  (check-equal? (list (list "Async shell command in ~/repo/src/: " #f #t) (string-append (git-status-test:path "repo/src") "\n"))
                (list (car (take-asked!)) (git:command-output (last-command))))
  (git-status-test:press! "q")
  (answer-line! "pwd")
  (in-file! git-mode:run-shell-command-in-root #f)
  (check-equal? (list (list "Async shell command in ~/repo/: " #f #t) (string-append (git-status-test:path "repo") "\n"))
                (list (car (take-asked!)) (git:command-output (last-command))))
  (git-status-test:press! "q"))

(test "with git-mode:command-folder-in-question? #f the question is Async shell command: "
  (options:set! git-mode:command-folder-in-question? #f)
  (answer-line! "true")
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:press! "! !")
  (check-equal? '(("Async shell command: " "git " #t)) (take-asked!))
  (options:unset! git-mode:command-folder-in-question?)
  (git-status-test:press! "q"))

(test "! ! git commit opens the message in Tuna, as c c does, since the line runs with git's editor"
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (answer-line! "git commit --allow-empty")
  (git-status-test:press-done! "! !")
  (let ([b (git-status-test:wait-until-shown "COMMIT_EDITMSG")])
    (check (buffers:with-buffer b (git-commit:mode)))
    (buffers:replace! b 1 1 "Typed commit\n")
    (git-status-test:press! "C-c C-c"))
  (test-runner:wait-until (lambda () (git:command-exit (last-command))))
  (check-equal? "Typed commit\n" (git-status-test:git-out "repo" "log" "-1" "--format=%s")))

(test "when a typed line ends, the repository's buffers refresh: a file it made shows among the untracked files"
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (answer-line! "echo made > made.txt")
  (git-status-test:press! "! s")
  (back-to-status!)
  (take-asked!)
  (git-status-test:show-files! '(untracked . #f))
  (check (member "made.txt" (git-status-test:status))))

(test "git-mode:start-line starts a line in the background as git-mode:start starts git: its end says Git finished, a refusal Git error"
  (let ([ended '()])
    (git-mode:start-line repo "printf x" (git:repository-root repo) '("/bin/sh" "-c") (lambda (c) (set! ended (cons (git:command-exit c) ended))))
    (git-status-test:settle!)
    (check-equal? '((0) ("Git finished")) (list ended (git-status-test:take-said!)))
    (git-mode:start-line repo "echo 'fatal: refused' >&2; exit 3" (git:repository-root repo) '("/bin/sh" "-c") (lambda (c) (void)) '(("EXTRA" . "x")))
    (git-status-test:settle!)
    (check-equal? '("Git error: refused [Type $ for details]") (git-status-test:take-said!))))

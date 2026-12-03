(import (tuna) (test) (test-user) (test-runner) (options) (commands) (buffers) (views) (layout) (ui) (runs) (transient) (git)
        (git-mode) (git-status) (git-bisect) (transient-test) (git-status-test) (git-bisect-test) (git-test repositories))

(define repo (git-bisect-test:repository!))

(define git! git-bisect-test:git!)

(define (asked) (git-status-test:take-asked!))

(define answer! git-status-test:answer!)

(define (said) (git-status-test:take-said!))

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define (commands-since n) (map git:command-arguments (list-tail (git:commands repo) n)))

(define (line-starting prefix)
  (find (lambda (l) (and (>= (string-length l) (string-length prefix)) (string=? prefix (substring l 0 (string-length prefix)))))
        (git-status-test:status)))

(define (run-by-name command)
  (map (lambda (c) (list (condition-who c) (condition-message c)))
       (test-runner:reports-during (lambda () (guard (c [#t (report c)]) (buffers:with-buffer (git-status-test:status-buffer) (commands:run command)))))))

(options:set! runs:shell '("/bin/sh" "-c"))

(test "B, not bisecting, shows the arguments and Start and Start script"
  (git-status-test:press! "B")
  (check-equal? '("Bisect" ("Arguments" ("- n" "Don't checkout commits" "--no-checkout") ("- p" "Follow only first parent of a merge" "--first-parent"))
                  ("Actions" ("B" "Start") ("s" "Start script")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "at level 6 the menu offers the old and new terms"
  (options:set! transient:default-level 6)
  (git-status-test:press! "B")
  (check-equal? '("Arguments" ("- n" "Don't checkout commits" "--no-checkout") ("- p" "Follow only first parent of a merge" "--first-parent")
                  ("= o" "Old/good term" "--term-old=") ("= n" "New/bad term" "--term-new="))
                (cadr (transient-test:menu)))
  (git-status-test:press! "C-g")
  (options:unset! transient:default-level))

(test "B B refuses with uncommitted changes, and when the good revision is no ancestor of the bad one"
  (git-test/repositories:write-file! "repo/a.txt" "dirty\n")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (answer! "main" "HEAD~4")
  (check-equal? '((git-bisect:start "Cannot bisect with uncommitted changes")) (git-status-test:press-reporting! "B B"))
  (asked)
  (git! "checkout" "a.txt")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (answer! "HEAD~4" "main")
  (check-equal? '((git-bisect:start "The good revision (main) has to be an ancestor of the bad one (HEAD~4)"))
                (git-status-test:press-reporting! "B B"))
  (asked)
  (check (not (git-bisect-test:bisecting?))))

(test "B B asks the bad revision, then the good one, says Bisecting..., runs git bisect start, keeps its output and draws three sections"
  (git-status-test:go-to! "Head:")
  (said)
  (answer! "" "HEAD~4")
  (git-status-test:press! "B B")
  (check-equal? '("Start bisect with bad revision (default main): " "Good revision: ") (asked))
  (check-equal? '("bisect" "start" "main" "HEAD~4") (last-command))
  (check-equal? '("Bisecting..." "Git finished" "Bisecting...done") (said))
  (check (git-status-test:contains? (git-bisect-test:output) "Bisecting: 1 revision left to test after this (roughly 1 step)"))
  (let ([lines (git-status-test:status)])
    (check (member "Bisecting: 1 revision left to test after this (roughly 1 step)" lines))
    (check (member (string-append "[" (git-bisect-test:hash "HEAD") "] Three") lines))
    (check (member "Bisect Rest (4)" lines))
    (check (member "Bisect Log (1)" lines))
    (check (member "git bisect start 'main' 'HEAD~4'…" lines))))

(test "B while bisecting offers Bad, Good, Skip, Reset and Run script, and Mark at level 6"
  (git-status-test:press! "B")
  (check-equal? '("Bisect" ("Actions" ("B" "Bad") ("g" "Good") ("k" "Skip") ("r" "Reset") ("s" "Run script"))) (transient-test:menu))
  (git-status-test:press! "C-g")
  (options:set! transient:default-level 6)
  (git-status-test:press! "B")
  (check-equal? '("Actions" ("B" "Bad") ("g" "Good") ("m" "Mark") ("k" "Skip") ("r" "Reset") ("s" "Run script")) (cadr (transient-test:menu)))
  (git-status-test:press! "C-g")
  (options:unset! transient:default-level))

(test "git-bisect:start while bisecting says Already bisecting"
  (check-equal? '((git-bisect:start "Already bisecting")) (run-by-name git-bisect:start)))

(test "Bisect Rest lists the commits left, and Bisect Log a step per git bisect line, hidden, holding its commits"
  (let ([lines (git-status-test:status)])
    (check (member (string-append (git-bisect-test:short-hash "main") " main Five") lines))
    (check (member (string-append (git-bisect-test:short-hash "main~1") " Four") lines))
    (check (member (string-append (git-bisect-test:short-hash "HEAD") " @ Three") lines))
    (check (member (string-append (git-bisect-test:short-hash "main~3") " Two") lines)))
  (ui:show-section! (git-status-test:view) (git-status-test:section '(bisect-item . "git bisect start 'main' 'HEAD~4'") '(bisect-log . #f)))
  (git-status-test:settle!)
  (let ([lines (git-status-test:status)])
    (check (member (string-append (git-bisect-test:short-hash "main") " bad Five") lines))
    (check (member (string-append (git-bisect-test:short-hash "main~4") " good Base") lines))))

(test "B g marks HEAD good; B B marks it bad; the end names the first bad commit as a commit row"
  (said)
  (git-status-test:press! "B g")
  (check-equal? '("bisect" "good") (last-command))
  (check-equal? '("Bisecting..." "Git finished" "Bisecting...done") (said))
  (check (member "Bisect Log (2)" (git-status-test:status)))
  (git-status-test:press! "B B")
  (check-equal? '("bisect" "bad") (last-command))
  (let ([first-bad (string-append (git-bisect-test:hash "main~1") " is the first bad commit")])
    (check (member first-bad (git-status-test:status)))
    (check-equal? 'commit (ui:section-type (car (ui:top-sections (views:buffer (git-status-test:view))))))
    (check-equal? (git-bisect-test:hash "main~1") (ui:section-value (car (ui:top-sections (views:buffer (git-status-test:view))))))
    (check (member "Bisect Log (4)" (git-status-test:status)))))

(test "the first bad commit's row is read from git's output in either wording, as git quotes the term from 2.55 on"
  (let ([first-bad (git-bisect-test:hash "main~3")] [file (git-status-test:path "repo/.git/BISECT_CMD_OUTPUT")])
    (for-each
      (lambda (wording)
        (call-with-output-file file (lambda (p) (put-string p (string-append first-bad wording "\n"))) 'replace)
        (git-bisect-test:git-mode-refresh! repo)
        (check (exists (lambda (s) (and (eq? 'commit (ui:section-type s)) (equal? first-bad (ui:section-value s))))
                       (ui:top-sections (views:buffer (git-status-test:view))))))
      '(" is the first bad commit" " is the first 'bad' commit"))))

(test "B r asks Reset bisect?; n keeps bisecting; y runs git bisect reset and deletes the saved output"
  (answer! #f)
  (check-equal? '((git-mode:confirm "Abort")) (git-status-test:press-reporting! "B r"))
  (check-equal? '("Reset bisect? ") (asked))
  (check (git-bisect-test:bisecting?))
  (answer! #t)
  (git-status-test:press! "B r")
  (asked)
  (check-equal? '("bisect" "reset") (last-command))
  (check (not (git-bisect-test:bisecting?)))
  (check (not (file-exists? (git-status-test:path "repo/.git/BISECT_CMD_OUTPUT"))))
  (check (not (line-starting "Bisect"))))

(test "with reset-bisect in git-mode:no-confirm, B r asks nothing"
  (git! "bisect" "start" "main" "main~4")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (options:set! git-mode:no-confirm (list (git-mode:confirmation reset-bisect)))
  (git-status-test:press! "B r")
  (check-equal? '() (asked))
  (check (not (git-bisect-test:bisecting?)))
  (options:unset! git-mode:no-confirm))

(test "git-bisect:good, bad, mark and skip, not bisecting, say Not bisecting"
  (check-equal? '((git-bisect:good "Not bisecting")) (run-by-name git-bisect:good))
  (check-equal? '((git-bisect:bad "Not bisecting")) (run-by-name git-bisect:bad))
  (check-equal? '((git-bisect:mark "Not bisecting")) (run-by-name git-bisect:mark))
  (check-equal? '((git-bisect:skip "Not bisecting")) (run-by-name git-bisect:skip)))

(test "a bisect started outside Tuna shows that no output was saved"
  (git! "bisect" "start" "main" "main~4")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (let ([lines (git-status-test:status)])
    (check (member "Bisecting: (no saved bisect output)" lines))
    (check (member "It appears you have invoked \"git bisect\" from a shell." lines)))
  (git-bisect-test:reset! repo))

(test "with --term-old= and --term-new=, B B asks with the terms as given, and B m asks which term HEAD has"
  (options:set! transient:default-level 6)
  (answer! "fixed" "broken" "" "HEAD~4")
  (git-status-test:press! "B = o = n B")
  (check-equal? '("Old/good term: " "New/bad term: " "Start bisect with broken revision (default main): " "fixed revision: ") (asked))
  (check-equal? '("bisect" "start" "--term-old=fixed" "--term-new=broken" "main" "HEAD~4") (last-command))
  (answer! "o")
  (git-status-test:press! "B m")
  (check-equal? '("Mark HEAD as ") (asked))
  (check-equal? '("bisect" "fixed") (last-command))
  (options:unset! transient:default-level)
  (git-bisect-test:reset! repo))

(test "B -p B starts following first parents, and Bisect Rest shows first parents"
  (answer! "" "HEAD~4")
  (git-status-test:press! "B - p B")
  (asked)
  (check-equal? '("bisect" "start" "--first-parent" "main" "HEAD~4") (last-command))
  (check (file-exists? (git-status-test:path "repo/.git/BISECT_FIRST_PARENT")))
  (git-bisect-test:reset! repo))

(test "with git-bisect:graph? #f, Bisect Rest draws no graph"
  (options:set! git-bisect:graph? #f)
  (git! "bisect" "start" "main" "main~4")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (check (member (string-append (git-bisect-test:short-hash "main") " main Five") (git-status-test:status)))
  (options:unset! git-bisect:graph?)
  (git-bisect-test:reset! repo))

(test "B s, not bisecting, asks the two revisions, then the shell command; starts, waiting, then runs git bisect run in the user's shell"
  (said)
  (answer! "" "HEAD~4" "! grep -q three a.txt")
  (let ([n (length (git:commands repo))])
    (git-status-test:press! "B s")
    (check-equal? '("Start bisect with bad revision (default main): " "Good revision: " "Bisect shell command: ") (asked))
    (check-equal? '(("bisect" "start" "main" "HEAD~4") ("bisect" "run" "/bin/sh" "-c" "! grep -q three a.txt")) (commands-since n)))
  (check-equal? '("Bisecting..." "Git finished" "Bisecting...done") (said))
  (check (exists (lambda (wording) (git-status-test:contains? (git-bisect-test:output) (string-append (git-bisect-test:hash "main~2") wording)))
                '(" is the first bad commit" " is the first 'bad' commit")))
  (check (member (string-append (git-bisect-test:hash "main~2") " is the first bad commit") (git-status-test:status)))
  (git-bisect-test:reset! repo))

(test "B s while bisecting asks only the shell command"
  (git! "bisect" "start" "main" "main~4")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (answer! "true")
  (git-status-test:press! "B s")
  (check-equal? '("Bisect shell command: ") (asked))
  (check-equal? '("bisect" "run" "/bin/sh" "-c" "true") (last-command))
  (git-bisect-test:reset! repo))

(test "B s whose start git refuses stops there, running no git bisect run"
  (options:set! transient:default-level 6)
  (answer! "same" "same" "" "HEAD~4" "true")
  (let ([n (length (git:commands repo))])
    (git-status-test:press! "B = o = n s")
    (asked)
    (check-equal? '(("bisect" "start" "main" "HEAD~4" "--term-old=same" "--term-new=same")) (commands-since n)))
  (check (exists (lambda (s) (git-status-test:contains? s "Git error")) (said)))
  (options:unset! transient:default-level))

(test "the dispatch menu lists B Bisect"
  (git-status:show repo)
  (git-status-test:settle!)
  (git-status-test:press! "?")
  (let ([groups (cdr (transient-test:menu))])
    (check (member '("B" "Bisect") (apply append (map (lambda (g) (if (string? (car g)) (cdr g) g)) groups)))))
  (git-status-test:press! "C-g"))

(test "a bisect limited to paths in a shell lists in Bisect Rest the commits left that touch them"
  (git! "bisect" "start" "main" "main~4" "--" "a.txt" "no such.txt")
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (let ([lines (git-status-test:status)])
    (check (member "Bisect Rest (2)" lines))
    (check (member (string-append (git-bisect-test:short-hash "main~2") " Three") lines))
    (check (member (string-append (git-bisect-test:short-hash "main~3") " @ Two") lines)))
  (git-bisect-test:reset! repo))

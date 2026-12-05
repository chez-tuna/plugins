(import (tuna) (test) (test-user) (test-runner) (options) (commands) (files) (buffers) (document) (views) (layout) (ui) (git) (git-mode) (git-status)
        (git-diff) (git-stash) (git-patches) (transient-test) (git-status-test) (git-test repositories) (git-patches-test))

(git-test/repositories:rewriting! "repo")

(define repo (git:find-repository (git-status-test:path "repo")))

(define root (git:repository-root repo))

(git-status:show repo)

(git-status-test:settle!)

(test "w shows the menu that applies mailed patches, starting with --3way; its signing entries are at levels 5 and 6"
  (git-status-test:press! "w")
  (check-equal? '("Apply patches"
                  ("Arguments" ("- 3" "Fall back on 3way merge" "*--3way") ("- p" "Remove leading slashes from paths" "-p")
                   ("- c" "Remove text before scissors line" "--scissors") ("- k" "Inhibit removal of email cruft" "--keep")
                   ("- b" "Limit removal of email cruft" "--keep-non-patch") ("- d" "Use author date as committer date" "--committer-date-is-author-date")
                   ("- t" "Use current time as author date" "--ignore-date"))
                  ("Apply" ("m" "maildir") ("w" "patches") ("a" "plain patch")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "w at level 6 shows the gpg signing and sign-off arguments"
  (git-patches-test:choose! "6")
  (git-status-test:press! "w C-x l")
  (check-equal? '(("- S" "Sign using gpg" "--gpg-sign=") ("+ s" "Add Signed-off-by trailer" "--signoff"))
                (list-tail (cdr (cadr (transient-test:menu))) 7))
  (git-patches-test:choose! "4")
  (git-status-test:press! "C-x l")
  (git-patches-test:take-chosen!)
  (git-status-test:press! "C-g"))

(test "w w applies the patch file at point with git am, asking Apply patch (FILE): with the file filled in; the commit is made"
  (git-patches-test:git! "format-patch" "-q" "-o" "../mail" "main~5..clean")
  (git-test/repositories:run! "" "cp" "mail/0001-Clean.patch" "repo/clean.patch")
  (git-patches-test:refresh! repo)
  (git-status-test:go-to-in! "clean.patch" '(untracked . #f))
  (git-patches-test:answer-file! (string-append root "clean.patch"))
  (git-status-test:press! "w w")
  (check-equal? (list (list "Apply patch (clean.patch): " root "clean.patch")) (git-patches-test:take-file-questions!))
  (check-equal? (list "am" "--3way" "--" (string-append root "clean.patch")) (git-patches-test:last-command repo))
  (check-equal? "Clean\n" (git-patches-test:out "log" "-1" "--format=%s"))
  (git-patches-test:git! "reset" "-q" "--hard" "main@{1}")
  (delete-file (string-append root "clean.patch"))
  (git-patches-test:refresh! repo))

(test "w w with the region over file rows applies those patches, asking nothing"
  (let ([before (git-patches-test:line "rev-parse" "HEAD")])
    (git-patches-test:git! "checkout" "-q" "-b" "side")
    (git-test/repositories:write-file! "repo/s.txt" "s\n")
    (git-patches-test:git! "add" "s.txt")
    (git-patches-test:git! "commit" "-qm" "Side")
    (git-patches-test:git! "checkout" "-q" "main")
    (git-patches-test:git! "format-patch" "-q" "-1" "-o" "../side-mail" "side")
    (git-test/repositories:run! "" "cp" "mail/0001-Clean.patch" "repo/y-clean.patch")
    (git-test/repositories:run! "" "cp" "side-mail/0001-Side.patch" "repo/z-side.patch")
    (git-patches-test:refresh! repo)
    (git-status-test:go-to-in! "y-clean.patch" '(untracked . #f))
    (views:set-mark! (git-status-test:view) (views:point (git-status-test:view)))
    (git-status-test:go-to-in! "z-side.patch" '(untracked . #f))
    (git-status-test:press! "w w")
    (views:set-mark! (git-status-test:view) #f)
    (check-equal? '() (git-patches-test:take-file-questions!))
    (check-equal? (list "am" "--3way" "--" (string-append root "y-clean.patch") (string-append root "z-side.patch")) (git-patches-test:last-command repo))
    (check-equal? "Side\nClean\n" (git-patches-test:out "log" "-2" "--format=%s"))
    (git-patches-test:git! "reset" "-q" "--hard" before)
    (git-patches-test:git! "branch" "-q" "-D" "side")
    (delete-file (string-append root "y-clean.patch"))
    (delete-file (string-append root "z-side.patch"))
    (git-patches-test:refresh! repo)))

(test "w m applies an mbox with git am"
  (git-patches-test:answer-file! (git-status-test:path "mail/0001-Clean.patch"))
  (git-status-test:press! "w m")
  (check-equal? (list (list "Apply mbox or Maildir: " root #f)) (git-patches-test:take-file-questions!))
  (check-equal? (list "am" "--3way" (git-status-test:path "mail/0001-Clean.patch")) (git-patches-test:last-command repo))
  (check-equal? "Clean\n" (git-patches-test:out "log" "-1" "--format=%s"))
  (git-patches-test:git! "reset" "-q" "--hard" "main@{1}")
  (git-patches-test:refresh! repo))

(test "with no git am stopped, continue, skip and abort raise Not applying any patches"
  (for-each
    (lambda (command)
      (check-equal? (list (list (car command) "Not applying any patches"))
                    (git-status-test:reports-during
                      (lambda () (views:call-with-view (git-status-test:view) (lambda () (commands:run (cdr command)))) (git-status-test:settle!)))))
    (list (cons 'git-patches:am-continue git-patches:am-continue) (cons 'git-patches:am-skip git-patches:am-skip)
          (cons 'git-patches:am-abort git-patches:am-abort))))

(test "while git am is stopped, w offers continue, skip and abort only; continue refuses with unstaged changes; abort asks nothing"
  (git-patches-test:git! "format-patch" "-q" "-o" "../conflicting" "main~5..other")
  (git-status-test:take-said!)
  (git-patches-test:take-file-questions!)
  (git-patches-test:answer-file! (git-status-test:path "conflicting/0001-Other.patch"))
  (git-status-test:press! "w m")
  (check (git-status-test:contains? (car (git-status-test:take-said!)) "Git error"))
  (check-equal? 'am (git:sequence-kind (git:sequence-state repo)))
  (git-status-test:press! "w")
  (check-equal? '("Apply patches" ("Actions" ("w" "Continue") ("s" "Skip") ("a" "Abort"))) (transient-test:menu))
  (git-status-test:press! "C-g")
  (git-test/repositories:write-file! "repo/x.txt" "changed\n")
  (check-equal? '((git-patches:am-continue "Cannot continue due to unstaged changes")) (git-status-test:press-reporting! "w w"))
  (git-patches-test:git! "checkout" "--" "x.txt")
  (git-status-test:press! "w a")
  (check-equal? '("am" "--abort") (git-patches-test:last-command repo))
  (check-equal? '(#f ()) (list (git:sequence-state repo) (git-patches-test:asked))))

(test "while git am is stopped, the w menu learns it from the git folder, without reading the patches git am has left"
  (let* ([reads 0] [count (lambda (next . arguments) (set! reads (+ reads 1)) (apply next arguments))])
    (git-patches-test:answer-file! (git-status-test:path "conflicting/0001-Other.patch"))
    (git-status-test:press! "w m")
    (git-status-test:take-said!)
    (advice-add! git:sequence-state count)
    (git-status-test:press! "w")
    (advice-remove! git:sequence-state count)
    (check-equal? '("Apply patches" ("Actions" ("w" "Continue") ("s" "Skip") ("a" "Abort"))) (transient-test:menu))
    (check-equal? 0 reads)
    (git-status-test:press! "a")))

(test "w w continues a stopped git am once its conflict is resolved and staged"
  (git-patches-test:answer-file! (git-status-test:path "conflicting/0001-Other.patch"))
  (git-status-test:press! "w m")
  (git-status-test:take-said!)
  (git-test/repositories:write-file! "repo/f.txt" "a\nB1\nc\n")
  (git-test/repositories:write-file! "repo/g.txt" "1\ntwo-other\n3\n4\nfive-other\n6\n")
  (git-patches-test:git! "add" "f.txt" "g.txt")
  (git-patches-test:refresh! repo)
  (git-status-test:press! "w w")
  (check-equal? '("am" "--continue") (git-patches-test:last-command repo))
  (check-equal? '(#f "Other\n") (list (git:sequence-state repo) (git-patches-test:out "log" "-1" "--format=%s")))
  (git-patches-test:git! "reset" "-q" "--hard" "main@{1}")
  (git-patches-test:refresh! repo))

(test "w s skips the patch git am stopped at"
  (git-patches-test:answer-file! (git-status-test:path "conflicting/0001-Other.patch"))
  (git-status-test:press! "w m")
  (git-status-test:take-said!)
  (git-status-test:press! "w s")
  (check-equal? '("am" "--skip") (git-patches-test:last-command repo))
  (check-equal? #f (git:sequence-state repo)))

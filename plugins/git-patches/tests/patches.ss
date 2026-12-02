(import (tuna) (test) (test-user) (test-runner) (options) (commands) (files) (buffers) (document) (views) (layout) (ui) (git) (git-mode) (git-status)
        (git-diff) (git-stash) (git-patches) (transient-test) (git-status-test) (git-test repositories))

(git-test/repositories:rewriting! "repo")

(define repo (git:find-repository (git-status-test:path "repo")))

(define root (git:repository-root repo))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (out . arguments) (apply git-status-test:git-out "repo" arguments))

(define (line . arguments) (let ([s (apply out arguments)]) (substring s 0 (- (string-length s) 1))))

(define (asked) (git-status-test:take-asked!))

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(define (exists? name) (file-exists? (string-append root name)))

(define %files '())

(define %file-questions '())

(define (answer-file! . answers) (set! %files (append %files answers)))

(define (take-file-questions!) (let ([q (reverse %file-questions)]) (set! %file-questions '()) q))

(options:set! ask:file-name-reader
  (case-lambda
    [(question) (ask:file-name question "" #f)]
    [(question folder) (ask:file-name question folder #f)]
    [(question folder initial)
     (set! %file-questions (cons (list question folder initial) %file-questions))
     (let ([a (car %files)]) (set! %files (cdr %files)) a)]))

(define %choices '())

(define (choose! . keys) (set! %choices (append %choices keys)))

(define %chosen '())

(define (take-chosen!) (let ([q (reverse %chosen)]) (set! %chosen '()) q))

(options:set! ask:choice-reader
  (lambda (question choices)
    (set! %chosen (cons question %chosen))
    (let ([key (car %choices)]) (set! %choices (cdr %choices)) (cdr (assoc key choices)))))

(define (refresh!)
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(define (status-line? text) (and (member text (git-status-test:status)) #t))

(git-status:show repo)
(git-status-test:settle!)

(test "W shows the patch menu: create, apply mailed patches, apply a plain patch, save a diff, request a pull"
  (git-status-test:press! "W")
  (check-equal? '("Patch" ("Actions" ("c" "Create patches") ("w" "Apply patches") ("a" "Apply plain patch") ("s" "Save diff as patch")
                           ("r" "Request pull")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "W c shows the format-patch menu: its mail arguments at level 6 and the interdiff, description and notes at level 5 are not drawn at the default level"
  (git-status-test:press! "W c")
  (check-equal? '("Create patches"
                  ("Patch arguments" ("C-m b" "Insert base commit" "--base=") ("C-m v" "Reroll count" "--reroll-count=")
                   ("C-m d r" "Insert range-diff" "--range-diff=") ("C-m p" "Subject Prefix" "--subject-prefix=")
                   ("C-m r" "RFC subject prefix" "--rfc") ("C-m l" "Add cover letter" "--cover-letter")
                   ("C-m o" "Output directory" "--output-directory="))
                  ("Diff arguments" ("- U" "Context lines" "-U") ("- M" "Detect renames" "--find-renames") ("- C" "Detect copies" "--find-copies")
                   ("- A" "Diff algorithm" "--diff-algorithm=") ("- -" "Limit to files" "-- "))
                  ("Actions" ("c" "Create patches")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "W c at level 7 shows the mail arguments, the interdiff, the cover's description, the notes and the whitespace switches"
  (choose! "7")
  (git-status-test:press! "W c C-x l")
  (check-equal? '("Create patches"
                  ("Mail arguments" ("C-m C-r" "In reply to" "--in-reply-to=") ("C-m s" "Thread style" "--thread=") ("C-m C-f" "From" "--from=")
                   ("C-m C-t" "To" "--to=") ("C-m C-c" "CC" "--cc="))
                  ("Patch arguments" ("C-m b" "Insert base commit" "--base=") ("C-m v" "Reroll count" "--reroll-count=")
                   ("C-m d i" "Insert interdiff" "--interdiff=") ("C-m d r" "Insert range-diff" "--range-diff=")
                   ("C-m p" "Subject Prefix" "--subject-prefix=") ("C-m r" "RFC subject prefix" "--rfc") ("C-m l" "Add cover letter" "--cover-letter")
                   ("C-m D" "Use branch description" "--cover-from-description=") ("C-m n" "Insert commentary from notes" "--notes=")
                   ("C-m o" "Output directory" "--output-directory="))
                  ("Diff arguments" ("- U" "Context lines" "-U") ("- M" "Detect renames" "--find-renames") ("- C" "Detect copies" "--find-copies")
                   ("- A" "Diff algorithm" "--diff-algorithm=") ("- -" "Limit to files" "-- ") ("- b" "Ignore whitespace changes" "--ignore-space-change")
                   ("- w" "Ignore all whitespace" "--ignore-all-space"))
                  ("Actions" ("c" "Create patches")))
                (transient-test:menu))
  (choose! "4")
  (git-status-test:press! "C-x l")
  (take-chosen!)
  (git-status-test:press! "C-g"))

(test "in the format-patch menu, --rfc and --subject-prefix= exclude each other"
  (git-status-test:answer! "WIP")
  (git-status-test:press! "W c C-m p")
  (git-status-test:press! "C-m r")
  (let ([groups (cdr (transient-test:menu))])
    (check-equal? '(("C-m p" "Subject Prefix" "--subject-prefix=") ("C-m r" "RFC subject prefix" "*--rfc"))
                  (filter (lambda (e) (member (car e) '("C-m p" "C-m r"))) (cdr (car groups)))))
  (asked)
  (git-status-test:press! "C-g"))

(test "W c c asks the range or commit, the current branch by default; a commit stands for its own change; the patches are written in the root"
  (git-status-test:go-to! "Head:")
  (git-status-test:answer! "")
  (git-status-test:press! "W c c")
  (check-equal? '("Create patches for range or commit (default main): ") (asked))
  (check-equal? '("format-patch" "main~..main" "--") (last-command))
  (check (exists? "0001-Polish-x.patch"))
  (git-status-test:answer! "main~2..main")
  (git-status-test:press! "W c c")
  (check-equal? '("format-patch" "main~2..main" "--") (last-command))
  (check (exists? "0002-Polish-x.patch"))
  (asked))

(test "W c c with the region over commit rows takes them, oldest to newest"
  (git-status-test:go-to! "Head:")
  (ui:show-section! (git-status-test:view) (git-status-test:section '(unpushed . "@{upstream}")))
  (git-status-test:go-to-in! "Polish x" '(unpushed . "@{upstream}"))
  (views:set-mark! (git-status-test:view) (views:point (git-status-test:view)))
  (git-status-test:go-to-in! "Edit x" '(unpushed . "@{upstream}"))
  (git-status-test:press! "W c c")
  (views:set-mark! (git-status-test:view) #f)
  (check-equal? (list "format-patch" (string-append (line "rev-parse" "main~1") "^.." (line "rev-parse" "main")) "--") (last-command))
  (check-equal? '() (asked)))

(test "W c with --cover-letter, a reroll count and an output folder visits the cover letter once git has written it; after a refused range it visits nothing"
  (git-status-test:go-to! "Head:")
  (git-status-test:answer! 2)
  (git-status-test:press! "W c C-m v")
  (git-test/repositories:run! "repo" "mkdir" "out")
  (answer-file! (string-append root "out"))
  (git-status-test:press! "C-m o")
  (git-status-test:press! "C-m l")
  (git-status-test:answer! "main~2..main")
  (git-status-test:press! "c")
  (check-equal? (string-append root "out/v2-0000-cover-letter.patch") (files:path (views:buffer (git-status-test:view))))
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:take-said!)
  (asked)
  (take-file-questions!)
  (git-status-test:answer! "a..b")
  (git-status-test:press! "W c C-m l c")
  (check-equal? '("Git error: bad revision 'a..b' [Type $ for details]") (git-status-test:take-said!))
  (check-equal? "*git: repo*" (git-status-test:shown-buffer))
  (asked))

(test "W a applies a patch file with git apply, asked with the file at point filled in"
  (git-test/repositories:write-file! "repo/x.txt" "x1\nx2\nx3\nfixed\n")
  (git-test/repositories:write-file! "repo/fix.patch" (out "diff"))
  (git! "checkout" "--" "x.txt")
  (refresh!)
  (git-status-test:go-to-in! "fix.patch" '(untracked . #f))
  (answer-file! (string-append root "fix.patch"))
  (git-status-test:press! "W a")
  (check-equal? '("Apply patch" ("Arguments" ("- i" "Also apply to index" "--index") ("- c" "Only apply to index" "--cached")
                                 ("- 3" "Fall back on 3way merge" "--3way"))
                  ("Actions" ("a" "Apply patch")))
                (transient-test:menu))
  (git-status-test:press! "a")
  (check-equal? (list (list "Apply patch: " root "fix.patch")) (take-file-questions!))
  (check-equal? (list "apply" "--" (string-append root "fix.patch")) (last-command))
  (check (git-status-test:contains? (git-status-test:short "repo") " M x.txt\n"))
  (git! "checkout" "--" "x.txt"))

(test "W s outside a diff buffer raises Only diff buffers can be saved as patches, asking nothing"
  (check-equal? '((git-patches:save "Only diff buffers can be saved as patches")) (git-status-test:press-reporting! "W s"))
  (check-equal? '() (take-file-questions!)))

(test "W s in a diff buffer writes its diff as a patch with the arguments git-patches:save-arguments returns for the buffer's, by default less --stat; with C-u the buffer's own"
  (check-equal? '("-U0") ((git-patches:save-arguments) '("--stat" "-U0")))
  (git-test/repositories:write-file! "repo/f.txt" "a\nB2\nc\nd\n")
  (refresh!)
  (layout:select! (layout:display-buffer (git-diff:show repo (git-diff:unstaged-spec) '("-U0"))))
  (git-status-test:settle!)
  (answer-file! (string-append root "../saved.patch"))
  (git-status-test:press! "W s")
  (check-equal? (list (list "Write patch file: " root #f)) (take-file-questions!))
  (check-equal? (out "diff" "-p" "-U0") (git-status-test:read-file "saved.patch"))
  (options:set! git-patches:save-arguments (lambda (arguments) '()))
  (answer-file! (string-append root "../plain.patch"))
  (git-status-test:press! "W s")
  (check-equal? (out "diff" "-p") (git-status-test:read-file "plain.patch"))
  (answer-file! (string-append root "../own.patch"))
  (git-status-test:press! "W C-u s")
  (options:unset! git-patches:save-arguments)
  (check-equal? (out "diff" "-p" "-U0") (git-status-test:read-file "own.patch"))
  (take-file-questions!)
  (git! "checkout" "--" "f.txt"))

(test "W s in a commit buffer writes the commit's own change, from its first parent, where Magit writes the working tree's"
  (layout:select! (layout:display-buffer (git-diff:show-revision repo "main~1" '())))
  (git-status-test:settle!)
  (answer-file! (string-append root "../commit.patch"))
  (git-status-test:press! "W s")
  (check-equal? (out "diff" "-p" "main~2" "main~1") (git-status-test:read-file "commit.patch"))
  (take-file-questions!)
  (layout:switch-to-buffer (git-status-test:status-buffer)))

(test "W s in a stash buffer writes the stash's change, from the commit it was made on"
  (git-test/repositories:write-file! "repo/f.txt" "a\nB2\nc\nstashed\n")
  (git! "stash" "push" "-q")
  (refresh!)
  (views:call-with-view (git-status-test:view) (lambda () (commands:run git-stash:show "stash@{0}")))
  (git-status-test:settle!)
  (answer-file! (string-append root "../stash.patch"))
  (git-status-test:press! "W s")
  (check-equal? (out "diff" "-p" "stash@{0}^" "stash@{0}") (git-status-test:read-file "stash.patch"))
  (check (git-status-test:contains? (git-status-test:read-file "stash.patch") "+stashed"))
  (take-file-questions!)
  (buffers:kill! (views:buffer (git-status-test:view)))
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git! "stash" "drop" "-q")
  (refresh!))

(test "W r asks the remote, the start, the upstream by default, and the end, and shows git request-pull's text in a buffer"
  (git! "push" "-q" "origin" "main:refs/heads/topic")
  (refresh!)
  (git-status-test:go-to! "Untracked files")
  (choose! "origin")
  (git-status-test:answer! "" "")
  (git-status-test:press! "W r")
  (check-equal? '("Remote (default origin): ") (take-chosen!))
  (check-equal? '("Start (default origin/main): " "End (default main): ") (asked))
  (check-equal? "*git-request-pull: repo*" (git-status-test:shown-buffer))
  (check (git-status-test:contains? (document:text (buffers:document (views:buffer (git-status-test:view)))) "The following changes since commit"))
  (layout:switch-to-buffer (git-status-test:status-buffer)))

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
  (choose! "6")
  (git-status-test:press! "w C-x l")
  (check-equal? '(("- S" "Sign using gpg" "--gpg-sign=") ("+ s" "Add Signed-off-by trailer" "--signoff"))
                (list-tail (cdr (cadr (transient-test:menu))) 7))
  (choose! "4")
  (git-status-test:press! "C-x l")
  (take-chosen!)
  (git-status-test:press! "C-g"))

(test "w w applies the patch file at point with git am, asking Apply patch (FILE): with the file filled in; the commit is made"
  (git! "format-patch" "-q" "-o" "../mail" "main~5..clean")
  (git-test/repositories:run! "" "cp" "mail/0001-Clean.patch" "repo/clean.patch")
  (refresh!)
  (git-status-test:go-to-in! "clean.patch" '(untracked . #f))
  (answer-file! (string-append root "clean.patch"))
  (git-status-test:press! "w w")
  (check-equal? (list (list "Apply patch (clean.patch): " root "clean.patch")) (take-file-questions!))
  (check-equal? (list "am" "--3way" "--" (string-append root "clean.patch")) (last-command))
  (check-equal? "Clean\n" (out "log" "-1" "--format=%s"))
  (git! "reset" "-q" "--hard" "main@{1}")
  (delete-file (string-append root "clean.patch"))
  (refresh!))

(test "w w with the region over file rows applies those patches, asking nothing"
  (let ([before (line "rev-parse" "HEAD")])
    (git! "checkout" "-q" "-b" "side")
    (git-test/repositories:write-file! "repo/s.txt" "s\n")
    (git! "add" "s.txt")
    (git! "commit" "-qm" "Side")
    (git! "checkout" "-q" "main")
    (git! "format-patch" "-q" "-1" "-o" "../side-mail" "side")
    (git-test/repositories:run! "" "cp" "mail/0001-Clean.patch" "repo/y-clean.patch")
    (git-test/repositories:run! "" "cp" "side-mail/0001-Side.patch" "repo/z-side.patch")
    (refresh!)
    (git-status-test:go-to-in! "y-clean.patch" '(untracked . #f))
    (views:set-mark! (git-status-test:view) (views:point (git-status-test:view)))
    (git-status-test:go-to-in! "z-side.patch" '(untracked . #f))
    (git-status-test:press! "w w")
    (views:set-mark! (git-status-test:view) #f)
    (check-equal? '() (take-file-questions!))
    (check-equal? (list "am" "--3way" "--" (string-append root "y-clean.patch") (string-append root "z-side.patch")) (last-command))
    (check-equal? "Side\nClean\n" (out "log" "-2" "--format=%s"))
    (git! "reset" "-q" "--hard" before)
    (git! "branch" "-q" "-D" "side")
    (delete-file (string-append root "y-clean.patch"))
    (delete-file (string-append root "z-side.patch"))
    (refresh!)))

(test "w m applies an mbox with git am"
  (answer-file! (git-status-test:path "mail/0001-Clean.patch"))
  (git-status-test:press! "w m")
  (check-equal? (list (list "Apply mbox or Maildir: " root #f)) (take-file-questions!))
  (check-equal? (list "am" "--3way" (git-status-test:path "mail/0001-Clean.patch")) (last-command))
  (check-equal? "Clean\n" (out "log" "-1" "--format=%s"))
  (git! "reset" "-q" "--hard" "main@{1}")
  (refresh!))

(test "with no git am stopped, continue, skip and abort raise Not applying any patches"
  (for-each
    (lambda (command)
      (check-equal? (list (list (car command) "Not applying any patches"))
                    (git-status-test:reports-during
                      (lambda () (views:call-with-view (git-status-test:view) (lambda () (commands:run (cdr command)))) (git-status-test:settle!)))))
    (list (cons 'git-patches:am-continue git-patches:am-continue) (cons 'git-patches:am-skip git-patches:am-skip)
          (cons 'git-patches:am-abort git-patches:am-abort))))

(test "while git am is stopped, w offers continue, skip and abort only; continue refuses with unstaged changes; abort asks nothing"
  (git! "format-patch" "-q" "-o" "../conflicting" "main~5..other")
  (git-status-test:take-said!)
  (take-file-questions!)
  (answer-file! (git-status-test:path "conflicting/0001-Other.patch"))
  (git-status-test:press! "w m")
  (check (git-status-test:contains? (car (git-status-test:take-said!)) "Git error"))
  (check-equal? 'am (git:sequence-kind (git:sequence-state repo)))
  (git-status-test:press! "w")
  (check-equal? '("Apply patches" ("Actions" ("w" "Continue") ("s" "Skip") ("a" "Abort"))) (transient-test:menu))
  (git-status-test:press! "C-g")
  (git-test/repositories:write-file! "repo/x.txt" "changed\n")
  (check-equal? '((git-patches:am-continue "Cannot continue due to unstaged changes")) (git-status-test:press-reporting! "w w"))
  (git! "checkout" "--" "x.txt")
  (git-status-test:press! "w a")
  (check-equal? '("am" "--abort") (last-command))
  (check-equal? '(#f ()) (list (git:sequence-state repo) (asked))))

(test "while git am is stopped, the w menu learns it from the git folder, without reading the patches git am has left"
  (let* ([reads 0] [count (lambda (next . arguments) (set! reads (+ reads 1)) (apply next arguments))])
    (answer-file! (git-status-test:path "conflicting/0001-Other.patch"))
    (git-status-test:press! "w m")
    (git-status-test:take-said!)
    (advice-add! git:sequence-state count)
    (git-status-test:press! "w")
    (advice-remove! git:sequence-state count)
    (check-equal? '("Apply patches" ("Actions" ("w" "Continue") ("s" "Skip") ("a" "Abort"))) (transient-test:menu))
    (check-equal? 0 reads)
    (git-status-test:press! "a")))

(test "w w continues a stopped git am once its conflict is resolved and staged"
  (answer-file! (git-status-test:path "conflicting/0001-Other.patch"))
  (git-status-test:press! "w m")
  (git-status-test:take-said!)
  (git-test/repositories:write-file! "repo/f.txt" "a\nB1\nc\n")
  (git-test/repositories:write-file! "repo/g.txt" "1\ntwo-other\n3\n4\nfive-other\n6\n")
  (git! "add" "f.txt" "g.txt")
  (refresh!)
  (git-status-test:press! "w w")
  (check-equal? '("am" "--continue") (last-command))
  (check-equal? '(#f "Other\n") (list (git:sequence-state repo) (out "log" "-1" "--format=%s")))
  (git! "reset" "-q" "--hard" "main@{1}")
  (refresh!))

(test "w s skips the patch git am stopped at"
  (answer-file! (git-status-test:path "conflicting/0001-Other.patch"))
  (git-status-test:press! "w m")
  (git-status-test:take-said!)
  (git-status-test:press! "w s")
  (check-equal? '("am" "--skip") (last-command))
  (check-equal? #f (git:sequence-state repo)))

(test "W and w are bound in Git buffers, and the dispatch menu offers w Apply patches and W Format patches"
  (git-status-test:press! "?")
  (let ([entries (cadr (transient-test:menu))])
    (check (member '("w" "Apply patches") entries))
    (check (member '("W" "Format patches") entries)))
  (git-status-test:press! "C-g"))

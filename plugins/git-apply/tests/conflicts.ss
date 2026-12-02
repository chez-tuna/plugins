(import (tuna) (test) (test-user) (test-runner) (options) (ask) (buffers) (document) (views) (layout) (layout-split) (editing) (files) (ui)
        (git) (git-mode) (git-status) (git-apply) (conflicts) (git-file) (git-status-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define (write! text) (git-test/repositories:write-file! "c/f.txt" text))

(define repo
  (begin
    (git! "" "init" "-q" "-b" "main" "c")
    (write! "a\nb\nc\n")
    (git-test/repositories:write-file! "c/g.txt" "1\n2\n3\n")
    (git! "c" "add" "f.txt" "g.txt")
    (git! "c" "commit" "-qm" "base")
    (git! "c" "checkout" "-q" "-b" "other")
    (write! "a\nOTHER\nc\n")
    (git-test/repositories:write-file! "c/g.txt" "1\nTWO\n3\n")
    (git! "c" "commit" "-qam" "other")
    (git! "c" "checkout" "-q" "main")
    (write! "a\nMAIN\nc\n")
    (git-test/repositories:write-file! "c/g.txt" "1\nzwei\n3\n")
    (git! "c" "commit" "-qam" "main")
    (git:find-repository (git-status-test:path "c"))))

(define conflicted "a\n<<<<<<< HEAD\nMAIN\n=======\nOTHER\n>>>>>>> other\nc\n")

(define (merge!)
  (git-status-test:settle!)
  (for-each (lambda (b) (when (files:path b) (buffers:set-modified! b #f) (buffers:kill! b))) (files:buffers))
  (git! "c" "reset" "-q" "--hard" "main")
  (git-test/repositories:run! "c" "sh" "-c" "git merge -q other >/dev/null 2>&1 || true")
  (set! %asked '())
  (git-status:show repo)
  (git-status-test:settle!)
  (ui:show-section! (git-status-test:view) (git-status-test:section '(file . "f.txt") '(unstaged . #f))))

(define (file) (git-status-test:read-file "c/f.txt"))


(define %choices '())
(define %asked '())
(options:set! ask:multiple-choice-reader
  (lambda (question options)
    (set! %asked (cons (cons question (map (lambda (o) (string-append (ask:option-key o) " " (ask:option-label o))) options)) %asked))
    (let ([key (car %choices)])
      (set! %choices (cdr %choices))
      (ask:option-value (find (lambda (o) (string=? key (ask:option-key o))) options)))))
(define (choose! . keys) (set! %choices keys))
(define (asked) (let ([a (reverse %asked)]) (set! %asked '()) a))

(define combined '(hunk . "@@@ -1,3 -1,3 +1,7 @@@"))

(define (refused who message keys) (check-equal? (list (list who message)) (git-status-test:press-reporting! keys)))

(merge!)

(test "a conflicted file shows as unmerged under both lists, its combined hunk under Unstaged changes with two prefix columns, and no Merging section"
  (check-equal? '("Head:     main main" "Unstaged changes (2)" "unmerged   f.txt" "@@@ -1,3 -1,3 +1,7 @@@" "  a" "++<<<<<<< HEAD" " +MAIN"
                  "++=======" "+ OTHER" "++>>>>>>> other" "  c" "unmerged   g.txt…" "Staged changes (2)" "unmerged   f.txt" "unmerged   g.txt" "Recent commits…")
                (git-status-test:status)))

(test "s on lines of the combined hunk, and k on them, raise Cannot un-/stage resolution hunks"
  (git-status-test:go-to-in! "++<<<<<<< HEAD" '(file . "f.txt") '(unstaged . #f))
  (views:set-mark! (git-status-test:view) (views:point (git-status-test:view)))
  (test-user:press! "C-e")
  (refused 'diff:lines-patch "Cannot un-/stage resolution hunks.  Stage the whole file" "s")
  (refused 'diff:reverse-lines-patch "Cannot un-/stage resolution hunks.  Stage the whole file" "k")
  (views:set-mark! (git-status-test:view) #f)
  (check-equal? conflicted (file)))

(test "k on one conflicted file asks which stage to check out; o takes ours and stages it"
  (git-status-test:go-to-section! '(file . "f.txt") '(unstaged . #f))
  (choose! "o")
  (git-status-test:press! "k")
  (check-equal? '(("For f.txt checkout: " "o our stage" "t their stage" "c conflict")) (asked))
  (check-equal? "a\nMAIN\nc\n" (file))
  (check-equal? "UU g.txt\n" (git-status-test:short "c")))

(test "t takes their stage and stages it; c writes the conflict back, unstaged"
  (merge!)
  (git-status-test:go-to-section! '(file . "f.txt") '(unstaged . #f))
  (choose! "t")
  (git-status-test:press! "k")
  (check-equal? "a\nOTHER\nc\n" (file))
  (check-equal? "M  f.txt\nUU g.txt\n" (git-status-test:short "c"))
  (merge!)
  (write! "a\nedited\nc\n")
  (git-status-test:go-to-section! '(file . "f.txt") '(unstaged . #f))
  (choose! "c")
  (git-status-test:press! "k")
  (check-equal? "a\n<<<<<<< ours\nMAIN\n=======\nOTHER\n>>>>>>> theirs\nc\n" (file))
  (check-equal? "UU f.txt\nUU g.txt\n" (git-status-test:short "c")))

(test "k on Unstaged changes with two conflicted files asks once for all; i asks for each"
  (merge!)
  (git-status-test:go-to-section! '(unstaged . #f))
  (choose! "i" "o" "t")
  (git-status-test:press! "k")
  (check-equal? '(("For these 2 files\n  f.txt\n  g.txt\ncheckout:\n" "o our stage" "t their stage" "c conflict" "i decide individually")
                  ("For f.txt checkout: " "o our stage" "t their stage" "c conflict")
                  ("For g.txt checkout: " "o our stage" "t their stage" "c conflict"))
                (asked))
  (check-equal? "M  g.txt\n" (git-status-test:short "c")))

(test "u on a conflicted file under Staged changes drops the conflict from the index; its markers stay as an unstaged change"
  (merge!)
  (git-status-test:go-to-section! '(file . "f.txt") '(staged . #f))
  (git-status-test:press! "u")
  (check-equal? " M f.txt\nUU g.txt\n" (git-status-test:short "c"))
  (check-equal? conflicted (file)))

(test "k on the combined hunk asks Discard hunk?, keeps the side point's line maps to, saves the file and stages it"
  (merge!)
  (git-status-test:go-to-in! "+ OTHER" '(file . "f.txt") '(unstaged . #f))
  (git-status-test:answer! #t)
  (git-status-test:press! "k")
  (check-equal? '("Discard hunk? ") (git-status-test:take-asked!))
  (check-equal? "a\nOTHER\nc\n" (file))
  (test-runner:wait-until (lambda () (string=? "M  f.txt\nUU g.txt\n" (git-status-test:short "c"))))
  (check-equal? #f (files:buffer-visiting (git-status-test:path "c/f.txt"))))

(test "k on a line of the combined hunk outside the conflict asks which side to keep of the next conflict; on a marker line it raises Not inside a version"
  (merge!)
  (git-status-test:go-to-in! "++<<<<<<< HEAD" '(file . "f.txt") '(unstaged . #f))
  (git-status-test:answer! #t)
  (check-equal? '((git-apply:discard "Not inside a version")) (git-status-test:press-reporting! "k"))
  (git-status-test:take-asked!)
  (git-status-test:go-to-in! "  a" '(file . "f.txt") '(unstaged . #f))
  (git-status-test:answer! #t)
  (choose! "o")
  (git-status-test:press! "k")
  (check-equal? '(("Keep side: " "o ours/upper" "b base" "t theirs/lower")) (asked))
  (check-equal? "a\nMAIN\nc\n" (file)))

(test "C-c ^ u and C-c ^ l on a conflicted hunk keep that side in the file and save it; a buffer already open stays, out of the mode"
  (merge!)
  (git-status-test:go-to-in! " +MAIN" '(file . "f.txt") '(unstaged . #f))
  (git-status-test:press! "C-c ^ l")
  (check-equal? "a\nOTHER\nc\n" (file))
  (merge!)
  (let ([b (files:visit (git-status-test:path "c/f.txt"))])
    (layout:switch-to-buffer (git-status-test:status-buffer))
    (git-status-test:settle!)
    (ui:show-section! (git-status-test:view) (git-status-test:section '(file . "f.txt") '(unstaged . #f)))
    (git-status-test:go-to-in! " +MAIN" '(file . "f.txt") '(unstaged . #f))
    (git-status-test:press! "C-c ^ u")
    (check-equal? "a\nMAIN\nc\n" (file))
    (check (buffers:live? b))
    (check (not (buffers:with-buffer b (conflicts:mode))))))

(test "RET on a conflicted file visits it at its first changed line, in conflicts:mode; RET on a hunk line visits that line"
  (merge!)
  (git-status-test:go-to-section! '(file . "f.txt") '(unstaged . #f))
  (git-status-test:press! "RET")
  (let ([b (views:buffer (git-status-test:view))])
    (test-runner:wait-until (lambda () (buffers:with-buffer b (conflicts:mode))))
    (check-equal? 2 (document:line (buffers:document b) (views:point (git-status-test:view))))
    (layout:switch-to-buffer (git-status-test:status-buffer))
    (git-status-test:settle!)
    (git-status-test:go-to-in! "+ OTHER" '(file . "f.txt") '(unstaged . #f))
    (git-status-test:press! "RET")
    (check-equal? 5 (document:line (buffers:document b) (views:point (git-status-test:view))))
    (layout:switch-to-buffer (git-status-test:status-buffer))
    (git-status-test:settle!)))

(test "e on a conflicted file shows its merge view; e elsewhere says Nothing to resolve here"
  (merge!)
  (git-status-test:go-to-section! '(file . "f.txt") '(unstaged . #f))
  (git-status-test:press! "e")
  (check (buffers:find "*merge: f.txt HEAD*"))
  (git-status-test:press! "C-c ^ q")
  (check-equal? #f (buffers:find "*merge: f.txt HEAD*"))
  (layout:switch-to-buffer (git-status-test:status-buffer))
  (git-status-test:settle!)
  (git-status-test:go-to! "Head:")
  (refused 'git-apply:merge-view "Nothing to resolve here" "e"))

(test "s on the conflicted file stages it as it stands"
  (merge!)
  (git-status-test:go-to-section! '(file . "f.txt") '(unstaged . #f))
  (git-status-test:press! "s")
  (check-equal? "M  f.txt\nUU g.txt\n" (git-status-test:short "c")))

(test "C-c ^ RET on a line of a conflicted hunk outside its conflict says Point not in conflict region and keeps nothing, as smerge-keep-current"
  (merge!)
  (git-status-test:go-to-in! "  a" '(file . "f.txt") '(unstaged . #f))
  (refused 'git-apply:keep-current "Point not in conflict region" "C-c ^ RET")
  (check-equal? conflicted (file)))

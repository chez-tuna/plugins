(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (options) (ask) (editing) (undo) (repeat)
        (diff-gutter) (diff-gutter-test))

(define committed "L1 ada\nL3 bob\nL4\nL5 bob\nL6\nL7\nL8\n")
(define staged "L1 ada\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8\n")
(define worktree "L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\n")

(define (fresh! name) (diff-gutter-test:visit! name worktree committed staged))

(define (messages-during keys)
  (map condition-message
       (test-runner:reports-during (lambda () (diff-gutter-test:press! keys)))))

(define said '())

(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(define (take-said!) (let ([s (reverse said)]) (set! said '()) s))

(define (go! b line) (diff-gutter-test:go-to-line! b line))

(define (opened) (map test-user:element-text (test-user:elements (diff-gutter-test:view-element) "diff-gutter-old-lines")))

(define (buttons)
  (map test-user:element-text (test-user:elements (diff-gutter-test:view-element) "ui-button")))

(test "C-x v * opens the hunk at point in place: its old lines above it and Stage, Revert and Close; again closes it"
  (let ([b (fresh! "show.py")])
    (go! b 1)
    (diff-gutter-test:press! "C-x v *")
    (check-equal? '("L1 ada\n") (opened))
    (check-equal? '("Stage" "Revert" "Close") (buttons))
    (diff-gutter-test:press! "C-x v *")
    (check-equal? '() (opened))))

(test "a staged hunk opens with Unstage and no Stage; several hunks may be open"
  (let ([b (fresh! "several.py")])
    (go! b 1)
    (diff-gutter-test:press! "C-x v *")
    (go! b 3)
    (diff-gutter-test:press! "C-x v *")
    (check-equal? '("L1 ada\n" "L4\n") (opened))
    (check-equal? '("Stage" "Revert" "Close" "Unstage" "Revert" "Close") (buttons))))

(test "an added hunk opens with no old lines; a click on a mark opens its hunk"
  (let ([b (fresh! "click.py")])
    (test-user:click-element! (list-ref (test-user:elements (diff-gutter-test:view-element) "diff-gutter-mark") 2))
    (check-equal? '() (opened))
    (check-equal? '("Stage" "Revert" "Close") (buttons))
    (test-user:click-element! (list-ref (test-user:elements (diff-gutter-test:view-element) "ui-button") 2))
    (check-equal? '() (buttons))))

(test "C-x v } closes what is open and opens the next hunk, moving to it; past the last it says There is no next change and moves nothing"
  (let ([b (fresh! "next.py")])
    (go! b 1)
    (diff-gutter-test:press! "C-x v *")
    (diff-gutter-test:press! "C-x v }")
    (check-equal? '("L4\n") (opened))
    (check-equal? 3 (diff-gutter-test:line-of b (views:point (layout:selected-view))))
    (diff-gutter-test:press! "C-x v } C-x v }")
    (take-said!)
    (diff-gutter-test:press! "C-x v }")
    (check-equal? '("There is no next change") (take-said!))
    (check-equal? 8 (diff-gutter-test:line-of b (views:point (layout:selected-view))))
    (go! b 1)
    (diff-gutter-test:press! "C-x v {")
    (check-equal? '("There is no previous change") (take-said!))))

(test "C-x v } does not repeat: } after it is typed"
  (let ([b (fresh! "no-repeat.py")])
    (go! b 1)
    (diff-gutter-test:press! "C-x v }")
    (diff-gutter-test:press! "}")
    (check-equal? "L1 work\nL3 bob\n}L4 staged\nL5 bob\nL6\nnew\nL7\n" (diff-gutter-test:text b))))

(test "C-x v n takes an unstaged hunk back to the staged text, unsaved and as one edit undo takes back, and asks nothing"
  (let ([b (fresh! "revert.py")])
    (go! b 1)
    (take-said!)
    (diff-gutter-test:press! "C-x v n")
    (check-equal? "L1 ada\nL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\n" (diff-gutter-test:text b))
    (check-equal? '("Hunk reverted") (take-said!))
    (check (buffers:modified? b))
    (check-equal? worktree (call-with-input-file (diff-gutter-test:path "revert.py") get-string-all))
    (diff-gutter-test:press! "C-/")
    (check-equal? worktree (diff-gutter-test:text b))))

(test "C-x v n on a staged hunk takes it to the committed text, the staged text staying, and the line is then an unstaged hunk; S stages the committed text, or n brings the staged text back"
  (let ([b (fresh! "steps.py")])
    (go! b 3)
    (diff-gutter-test:press! "C-x v n")
    (check-equal? "L1 work\nL3 bob\nL4\nL5 bob\nL6\nnew\nL7\n" (diff-gutter-test:text b))
    (check-equal? staged (diff-gutter-test:staged b))
    (check-equal? '((1 changed #f) (3 changed #f) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b))
    (go! b 3)
    (diff-gutter-test:press! "C-x v n")
    (check-equal? worktree (diff-gutter-test:text b))
    (check-equal? '((1 changed #f) (3 changed #t) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b))
    (go! b 3)
    (diff-gutter-test:press! "C-x v n")
    (go! b 3)
    (diff-gutter-test:press! "C-x v S")
    (check-equal? committed (diff-gutter-test:staged b))
    (check-equal? '((1 changed #f) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b))))

(test "C-x v n on a deletion's mark puts the deleted lines back"
  (let ([b (fresh! "deleted.py")])
    (go! b 8)
    (diff-gutter-test:press! "C-x v n")
    (check-equal? "L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\nL8\n" (diff-gutter-test:text b))))

(test "C-x v n with no hunk at point says No hunk at point, though hunks follow"
  (let ([b (fresh! "none.py")])
    (go! b 2)
    (check-equal? '("No hunk at point") (messages-during "C-x v n"))
    (check-equal? worktree (diff-gutter-test:text b))))

(test "C-x v S writes the hunk at point into the staged text as the buffer has it, unsaved text included, the rest unchanged; its mark turns hollow"
  (let ([b (fresh! "stage.py")])
    (go! b 1)
    (test-user:type! "more ")
    (go! b 1)
    (take-said!)
    (diff-gutter-test:press! "C-x v S")
    (check-equal? "more L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8\n" (diff-gutter-test:staged b))
    (check-equal? '("Hunk staged") (take-said!))
    (check-equal? '((1 changed #t) (3 changed #t) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b))
    (check-equal? '(1 "changed" #t #t) (car (diff-gutter-test:marks)))))

(test "C-x v S with the region over lines 1 to 6 stages only the changed lines it holds, each as its own hunk"
  (let ([b (fresh! "region.py")] [v (layout:selected-view)])
    (views:set-mark! v (document:line-start (buffers:document b) 2))
    (views:set-point! v (document:line-start (buffers:document b) 7))
    (take-said!)
    (diff-gutter-test:press! "C-x v S")
    (check-equal? "L1 ada\nL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\nL8\n" (diff-gutter-test:staged b))
    (check-equal? '("Hunk staged") (take-said!))
    (views:set-mark! v 1)
    (views:set-point! v (document:line-start (buffers:document b) 7))
    (diff-gutter-test:set-staged! b staged)
    (diff-gutter:refresh-base! b)
    (diff-gutter-test:press! "C-x v S")
    (check-equal? "L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\nL8\n" (diff-gutter-test:staged b))
    (check-equal? '("Staged 2 hunks") (take-said!))
    (views:set-mark! v #f)))

(test "C-x v U puts the committed lines back into the staged text for a staged hunk; its mark turns filled"
  (let ([b (fresh! "unstage.py")])
    (go! b 3)
    (take-said!)
    (diff-gutter-test:press! "C-x v U")
    (check-equal? committed (diff-gutter-test:staged b))
    (check-equal? '("Hunk unstaged") (take-said!))
    (check-equal? '(3 "changed" #f #f) (cadr (diff-gutter-test:marks)))))

(test "C-x v U acts on an unstaged hunk whose staged text differs from the committed text, as after a staged hunk is reverted"
  (let ([b (fresh! "unstage-reverted.py")])
    (go! b 3)
    (diff-gutter-test:press! "C-x v n")
    (go! b 3)
    (diff-gutter-test:press! "C-x v U")
    (check-equal? committed (diff-gutter-test:staged b))
    (check-equal? '((1 changed #f) (6 added #f) (8 deleted #f)) (diff-gutter-test:hunks b))))

(test "C-x v S on a staged hunk says Hunk already staged; C-x v U where nothing is staged says Hunk has nothing staged"
  (let ([b (fresh! "refusals.py")])
    (go! b 3)
    (check-equal? '("Hunk already staged") (messages-during "C-x v S"))
    (go! b 1)
    (check-equal? '("Hunk has nothing staged") (messages-during "C-x v U"))
    (check-equal? staged (diff-gutter-test:staged b))))

(test "C-x v S where the base cannot stage says Staging is not supported here"
  (let ([b (diff-gutter-test:visit! "nostage.py" worktree committed staged #f)])
    (go! b 1)
    (check-equal? '("Staging is not supported here") (messages-during "C-x v S"))))

(test "C-x v S reads the base again first, so what another program staged since is kept"
  (let ([b (fresh! "outside.py")])
    (diff-gutter-test:set-staged! b "L1 ada\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8 outside\n")
    (go! b 1)
    (diff-gutter-test:press! "C-x v S")
    (check-equal? "L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nL7\nL8 outside\n" (diff-gutter-test:staged b))))

(test "staging keeps the staged text's CR LF ends and mark"
  (let ([b (diff-gutter-test:visit! "crlf.txt" "\xFEFF;a\r\nB\r\n" "\xFEFF;a\r\nb\r\n" "\xFEFF;a\r\nb\r\n")])
    (go! b 2)
    (diff-gutter-test:press! "C-x v S")
    (check-equal? (string->utf8 "\xFEFF;a\r\nB\r\n") (diff-gutter-test:staged-bytes b))))

(test "the keys repeat: n, S and U go on after their C-x v command"
  (let ([b (fresh! "repeat.py")])
    (go! b 1)
    (diff-gutter-test:press! "C-x v S")
    (go! b 6)
    (diff-gutter-test:press! "C-x v ] n")
    (check-equal? "L1 work\nL3 bob\nL4 staged\nL5 bob\nL6\nnew\nL7\nL8\n" (diff-gutter-test:text b))))

(test "with diff-gutter:mode off in a buffer, no marks and no gutter, and its keys are not bound there"
  (let ([b (fresh! "off.py")])
    (buffers:with-buffer b (options:set-local! diff-gutter:mode #f))
    (check (not (diff-gutter-test:gutter-drawn?)))
    (check-equal? '() (diff-gutter-test:marks))
    (check-equal? '("C-x v is undefined") (messages-during "C-x v ]"))
    (buffers:with-buffer b (options:unset-local! diff-gutter:mode))))

(test "a buffer no finder answers for, as a buffer visiting no file, has no marks and no gutter"
  (let ([scratch (buffers:make (buffers:free-name "*scratch*") "text\n")])
    (layout:switch-to-buffer scratch)
    (check (not (diff-gutter-test:gutter-drawn?)))
    (check-equal? '() (diff-gutter:hunks scratch))))

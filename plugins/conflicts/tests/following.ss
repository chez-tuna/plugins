(import (tuna) (hooks) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (options) (modes) (editing) (undo)
        (conflicts) (conflicts-test))

(define merged "1\n<<<<<<< HEAD\ntwo-mine\n3\n=======\ntwo-other\n3\n>>>>>>> other\n6\n")

(define diff3 "a\n<<<<<<< HEAD\nB2\n||||||| base\nb\n=======\nB1\n>>>>>>> other\nc\n")

(define (faces b)
  (map (lambda (span) (list (conflicts-test:line-of b (car span)) (cdr (assq 'face (caddr span)))))
       (filter (lambda (span) (assq 'face (caddr span)))
               (apply append (map (lambda (layer) (buffers:spans layer 0 (document:length (buffers:document b)))) (buffers:layers b))))))

(define (buttons)
  (map test-user:element-text
       (apply append (map (lambda (e) (test-user:elements e "ui-button")) (test-user:elements (test-user:screen) "conflicts-buttons")))))

(test "visiting a file a check calls conflicted marks it, turns the mode on, moves point to the first conflict and says so"
  (conflicts-test:take-said!)
  (let ([b (conflicts-test:visit! "visit.txt" merged #t)])
    (check (conflicts-test:on? b))
    (check-equal? "Conflicts" (modes:lighter conflicts:mode))
    (check-equal? 2 (conflicts-test:point-line b))
    (check-equal? (list (string-append "There are unresolved conflicts in " (conflicts-test:path "visit.txt"))) (conflicts-test:take-said!))))

(test "each side's lines are drawn in its face and the marker lines in theirs, with buttons above the conflict: Keep for each side, both and the base, and Merge view"
  (let ([b (conflicts-test:visit! "faces.txt" diff3 #t)])
    (check-equal? '((2 "conflicts.markers") (3 "conflicts.upper") (4 "conflicts.markers") (5 "conflicts.base") (6 "conflicts.markers")
                    (7 "conflicts.lower") (8 "conflicts.markers"))
                  (list-sort (lambda (a b) (< (car a) (car b))) (faces b)))
    (check-equal? '("Keep HEAD" "Keep other" "Keep both" "Keep base" "Merge view") (buttons))))

(test "a button keeps its side of its conflict"
  (let ([b (conflicts-test:visit! "click.txt" diff3 #t)])
    (conflicts-test:go-to-line! b 1)
    (test-user:click-element! (cadr (apply append (map (lambda (e) (test-user:elements e "ui-button")) (test-user:elements (test-user:screen) "conflicts-buttons")))))
    (check-equal? "a\nB1\nc\n" (conflicts-test:text b))
    (test-user:press! "C-/")
    (test-user:click-element! (caddr (apply append (map (lambda (e) (test-user:elements e "ui-button")) (test-user:elements (test-user:screen) "conflicts-buttons")))))
    (check-equal? "a\nB2\nB1\nc\n" (conflicts-test:text b))))

(test "point moved after the visit, as by the command that visited, stays where it was put"
  (conflicts-test:write-file! "moved.txt" merged)
  (conflicts-test:set-conflicted! "moved.txt" #t)
  (let* ([before (conflicts-test:checks "moved.txt")] [b (files:visit (conflicts-test:path "moved.txt"))])
    (layout:switch-to-buffer b)
    (conflicts-test:go-to-line! b 4)
    (test-runner:wait-until (lambda () (> (conflicts-test:checks "moved.txt") before)))
    (test-user:settle)
    (check (conflicts-test:on? b))
    (check-equal? 4 (conflicts-test:point-line b))))

(test "markers in a file no check calls conflicted are no conflict: no mode, no faces, no buttons"
  (let ([b (conflicts-test:visit! "plain.txt" merged #f)])
    (check (not (conflicts-test:on? b)))
    (check-equal? '() (faces b))
    (check-equal? '() (buttons))
    (check-equal? 1 (conflicts-test:point-line b))))

(test "conflicts:start marks such a buffer, turns the mode on and goes to the first conflict; with none it says No conflicts"
  (let ([b (conflicts-test:visit! "start.txt" merged #f)])
    (conflicts-test:run! conflicts:start)
    (check (conflicts-test:on? b))
    (check-equal? 2 (conflicts-test:point-line b)))
  (let ([b (conflicts-test:visit! "none.txt" "a\nb\n" #f)])
    (conflicts-test:take-said!)
    (conflicts-test:run! conflicts:start)
    (check (not (conflicts-test:on? b)))
    (check-equal? '("No conflicts") (conflicts-test:take-said!))))

(test "a buffer already open when its file gains markers follows on the revert: marked, mode on, point to the first conflict, the message"
  (let ([b (conflicts-test:visit! "revert.txt" "1\ntwo\n3\n6\n" #f)])
    (check (not (conflicts-test:on? b)))
    (conflicts-test:take-said!)
    (conflicts-test:revert! b "revert.txt" merged #t)
    (check (conflicts-test:on? b))
    (check-equal? 2 (conflicts-test:point-line b))
    (check-equal? (list (string-append "There are unresolved conflicts in " (conflicts-test:path "revert.txt"))) (conflicts-test:take-said!))))

(test "a revert of a buffer already in the mode leaves point; a revert keeping a conflict keeps the mark though no check calls the file conflicted"
  (let ([b (conflicts-test:visit! "kept.txt" merged #t)])
    (conflicts-test:go-to-line! b 1)
    (conflicts-test:revert! b "kept.txt" (string-append merged "7\n") #t)
    (check-equal? 1 (conflicts-test:point-line b))
    (conflicts-test:revert! b "kept.txt" (string-append merged "8\n") #f)
    (check (conflicts-test:on? b))
    (conflicts-test:go-to-line! b 3)
    (test-user:press! "C-c ^ u")
    (test-user:press! "C-x C-s")
    (check-equal? '("kept.txt") (conflicts-test:wait-resolved! "kept.txt"))))

(test "a revert whose text holds no conflict, as after the merge is aborted, unmarks the buffer and turns the mode off"
  (let ([b (conflicts-test:visit! "aborted.txt" merged #t)])
    (conflicts-test:revert! b "aborted.txt" "1\ntwo-mine\n3\n6\n" #f)
    (check (not (conflicts-test:on? b)))
    (test-user:type! "x")
    (test-user:press! "C-x C-s")
    (check-equal? '() (conflicts-test:take-resolved!))))

(test "turning the mode off by hand unmarks the buffer: an edit does not turn it on again, and a save resolves nothing"
  (let ([b (conflicts-test:visit! "off.txt" merged #t)])
    (buffers:with-buffer b (options:set-local! conflicts:mode #f))
    (check (not (conflicts-test:on? b)))
    (conflicts-test:go-to-line! b 1)
    (test-user:type! "x")
    (check (not (conflicts-test:on? b)))
    (test-user:press! "C-x C-s")
    (check-equal? '() (conflicts-test:take-resolved!))))

(test "saving a conflicted buffer with no conflict left calls conflicts:resolved once, whether the mode left or not; markers left call nothing"
  (let ([b (conflicts-test:visit! "save.txt" diff3 #t)])
    (conflicts-test:take-resolved!)
    (test-user:press! "C-x C-s")
    (check-equal? '() (conflicts-test:take-resolved!))
    (test-user:press! "C-c ^ b")
    (check (not (conflicts-test:on? b)))
    (test-user:press! "C-x C-s")
    (check-equal? '("save.txt") (conflicts-test:wait-resolved! "save.txt"))
    (test-user:type! "y")
    (test-user:press! "C-x C-s")
    (check-equal? '() (conflicts-test:take-resolved!)))
  (options:set! conflicts:mark-resolved? #f)
  (let ([b (conflicts-test:visit! "unmarked.txt" diff3 #t)])
    (test-user:press! "C-c ^ b")
    (test-user:press! "C-x C-s")
    (check-equal? '() (conflicts-test:take-resolved!)))
  (options:unset! conflicts:mark-resolved?))

(test "with conflicts:auto-leave? false, the mode stays on when the last conflict goes"
  (options:set! conflicts:auto-leave? #f)
  (let ([b (conflicts-test:visit! "stay.txt" merged #t)])
    (test-user:press! "C-c ^ l")
    (check (conflicts-test:on? b)))
  (options:unset! conflicts:auto-leave?))

(test "a parser of conflicts:parsers adds a marker style; a region an earlier entry found is not offered twice"
  (let ([parse (lambda (doc start end)
                 (let ([text (document:text doc)])
                   (if (and (>= (string-length text) 4) (string=? (substring text 0 4) "%%%%"))
                       (list (conflicts:conflict 1 (- (document:length doc) 1) (list (conflicts:side "left" "L\n" #f #f) (conflicts:side "right" "R\n" #f #f)) #f))
                       '())))])
    (hooks:add! conflicts:parsers parse 10)
    (let ([b (conflicts-test:visit! "jj.txt" "%%%% jj\nx\n" #t)])
      (check-equal? '(("left" "right")) (map (lambda (c) (map conflicts:side-label (conflicts:conflict-sides c))) (conflicts:conflicts b)))
      (test-user:press! "C-c ^ l")
      (check-equal? "R\n" (conflicts-test:text b)))
    (hooks:remove! conflicts:parsers parse)))

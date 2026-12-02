(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (layout) (views) (options) (editing) (repeat) (undo)
        (conflicts) (conflicts-test))

;; git merge other's g.txt: one conflict of two parts.
(define merged "1\n<<<<<<< HEAD\ntwo-mine\n3\n4\nfive-mine\n=======\ntwo-other\n3\n4\nfive-other\n>>>>>>> other\n6\n")

;; The same with merge.conflictStyle diff3: two conflicts with a base.
(define diff3 (string-append "1\n<<<<<<< HEAD\ntwo-mine\n||||||| be86ecd\n2\n=======\ntwo-other\n>>>>>>> other\n3\n4\n"
                             "<<<<<<< HEAD\nfive-mine\n||||||| be86ecd\n5\n=======\nfive-other\n>>>>>>> other\n6\n"))

(define %files 0)

(define (fresh! text)
  (set! %files (+ %files 1))
  (conflicts-test:visit! (format "g~a.txt" %files) text #t))

(define (sides b)
  (map (lambda (c) (list (map conflicts:side-label (conflicts:conflict-sides c)) (map conflicts:side-text (conflicts:conflict-sides c))
                         (let ([base (conflicts:conflict-base c)]) (and base (list (conflicts:side-label base) (conflicts:side-text base))))))
       (conflicts:conflicts b)))

(test "git's two-part and diff3 markers are read as conflicts, upper side first, with their labels, texts and base"
  (let ([b (fresh! merged)])
    (check-equal? '((("HEAD" "other") ("two-mine\n3\n4\nfive-mine\n" "two-other\n3\n4\nfive-other\n") #f)) (sides b))
    (let ([c (car (conflicts:conflicts b))])
      (check-equal? '(2 13) (list (conflicts-test:line-of b (conflicts:conflict-start c)) (conflicts-test:line-of b (conflicts:conflict-end c))))))
  (let ([b (fresh! diff3)])
    (check-equal? '((("HEAD" "other") ("two-mine\n" "two-other\n") ("be86ecd" "2\n"))
                    (("HEAD" "other") ("five-mine\n" "five-other\n") ("be86ecd" "5\n")))
                  (sides b))))

(test "markers longer than seven characters, all of one length, are read; a lone marker line is no conflict"
  (let ([b (fresh! "a\n<<<<<<<<<< ours\nx\n==========\ny\n>>>>>>>>>> theirs\n<<<<<<< stray\nb\n")])
    (check-equal? '((("ours" "theirs") ("x\n" "y\n") #f)) (sides b))))

(test "C-c ^ u keeps the upper side in one edit, point at its start; the conflict's last leaving turns the mode off; undo brings both back"
  (let ([b (fresh! merged)])
    (check (conflicts-test:on? b))
    (check-equal? 2 (conflicts-test:point-line b))
    (test-user:press! "C-c ^ u")
    (check-equal? "1\ntwo-mine\n3\n4\nfive-mine\n6\n" (conflicts-test:text b))
    (check-equal? 2 (conflicts-test:point-line b))
    (check (not (conflicts-test:on? b)))
    (test-user:press! "C-/")
    (check-equal? merged (conflicts-test:text b))
    (check (conflicts-test:on? b))))

(test "C-c ^ l and C-c ^ o keep the lower side; C-c ^ m keeps the upper"
  (let ([b (fresh! diff3)])
    (test-user:press! "C-c ^ l")
    (conflicts-test:go-to-line! b 5)
    (test-user:press! "C-c ^ m")
    (check-equal? "1\ntwo-other\n3\n4\nfive-mine\n6\n" (conflicts-test:text b))
    (test-user:press! "C-/")
    (test-user:press! "C-/")
    (test-user:press! "C-c ^ o")
    (check-equal? "1\ntwo-other\n3\n4\n<<<<<<< HEAD\nfive-mine\n||||||| be86ecd\n5\n=======\nfive-other\n>>>>>>> other\n6\n" (conflicts-test:text b))))

(test "C-c ^ b keeps the base; in a conflict without one it raises No base"
  (let ([b (fresh! diff3)])
    (test-user:press! "C-c ^ b")
    (check-equal? "1\n2\n3\n4\n" (substring (conflicts-test:text b) 0 8)))
  (let ([b (fresh! merged)])
    (check-equal? '("No base") (conflicts-test:messages-during "C-c ^ b"))
    (check-equal? merged (conflicts-test:text b))))

(test "C-c ^ a keeps every side, upper, base, lower, without markers"
  (let ([b (fresh! diff3)])
    (test-user:press! "C-c ^ a")
    (check-equal? "1\ntwo-mine\n2\ntwo-other\n3\n" (substring (conflicts-test:text b) 0 25))))

(test "C-c ^ RET keeps the side point is in, point keeping its place in it; on a marker line it raises Not inside a version"
  (let ([b (fresh! merged)])
    (check-equal? '("Not inside a version") (conflicts-test:messages-during "C-c ^ RET"))
    (conflicts-test:go-to-line! b 4)
    (test-user:press! "C-c ^ RET")
    (check-equal? "1\ntwo-mine\n3\n4\nfive-mine\n6\n" (conflicts-test:text b))
    (check-equal? 3 (conflicts-test:point-line b))
    (test-user:press! "C-/")
    (conflicts-test:go-to-line! b 9)
    (test-user:press! "C-c ^ RET")
    (check-equal? "1\ntwo-other\n3\n4\nfive-other\n6\n" (conflicts-test:text b))))

(test "a keep outside a conflict raises Point not in conflict region and changes nothing"
  (let ([b (fresh! merged)])
    (conflicts-test:go-to-line! b 1)
    (check-equal? '("Point not in conflict region") (conflicts-test:messages-during "C-c ^ u"))
    (check-equal? merged (conflicts-test:text b))))

(test "a conflict inside another's side raises There is a nested conflict"
  (let ([b (fresh! "a\n<<<<<<< HEAD\nx\n<<<<<<< inner\ny\n=======\nz\n>>>>>>> inner\n=======\nw\n>>>>>>> other\nb\n<<<<<<< HEAD\np\n=======\nq\n>>>>>>> other\n")])
    (conflicts-test:go-to-line! b 3)
    (check-equal? '("There is a nested conflict") (conflicts-test:messages-during "C-c ^ u"))
    (check-equal? 1 (length (conflicts:conflicts b)))))

(test "C-c ^ n moves to the next conflict's first marker; from the last one's first marker, to the end; from inside the last, it raises No next conflict"
  (let ([b (fresh! diff3)])
    (check-equal? 2 (conflicts-test:point-line b))
    (test-user:press! "C-c ^ n")
    (check-equal? 11 (conflicts-test:point-line b))
    (test-user:press! "C-c ^ n")
    (check-equal? (- (document:length (buffers:document b)) 1) (conflicts-test:point))
    (conflicts-test:go-to-line! b 12)
    (check-equal? '("No next conflict") (conflicts-test:messages-during "C-c ^ n"))
    (check-equal? 12 (conflicts-test:point-line b))))

(test "C-c ^ p moves to the previous conflict's first marker, and before the first raises No previous conflict; a count moves that many"
  (let ([b (fresh! diff3)])
    (conflicts-test:go-to-line! b 17)
    (test-user:press! "C-c ^ p")
    (check-equal? 11 (conflicts-test:point-line b))
    (test-user:press! "C-c ^ p")
    (check-equal? 2 (conflicts-test:point-line b))
    (check-equal? '("No previous conflict") (conflicts-test:messages-during "C-c ^ p"))
    (conflicts-test:go-to-line! b 1)
    (test-user:press! "C-u 2 C-c ^ n")
    (check-equal? 11 (conflicts-test:point-line b))))

(test "after a key of C-c ^, n, p, u, l, b and a repeat without the prefix"
  (let ([b (fresh! diff3)])
    (test-user:press! "C-c ^ n")
    (test-user:press! "p")
    (check-equal? 2 (conflicts-test:point-line b))
    (test-user:press! "n")
    (test-user:press! "u")
    (check-equal? "1\n<<<<<<< HEAD\n" (substring (conflicts-test:text b) 0 15))
    (check-equal? 1 (length (conflicts:conflicts b)))))

(test "C-c ^ C joins the conflict with the next, the text between in every side; with no next it raises No next conflict"
  (let ([b (fresh! diff3)])
    (test-user:press! "C-c ^ C")
    (check-equal? '((("HEAD" "other") ("two-mine\n3\n4\nfive-mine\n" "two-other\n3\n4\nfive-other\n") ("be86ecd" "2\n3\n4\n5\n"))) (sides b))
    (check-equal? '("No next conflict") (conflicts-test:messages-during "C-c ^ C"))))

(test "conflicts:keep! and conflicts:keep-all! keep from code; a side of another conflict is refused"
  (let* ([b (fresh! diff3)] [cs (conflicts:conflicts b)])
    (check-raises assertion-violation? (conflicts:keep! b (car cs) (car (conflicts:conflict-sides (cadr cs)))))
    (conflicts:keep! b (cadr cs) (cadr (conflicts:conflict-sides (cadr cs))))
    (conflicts:keep-all! b (car (conflicts:conflicts b)))
    (check-equal? "1\ntwo-mine\n2\ntwo-other\n3\n4\nfive-other\n6\n" (conflicts-test:text b))))

(test "C-c ^ r and C-c ^ = are undefined, as is any C-c ^ key where the mode is off"
  (let ([b (fresh! merged)])
    (check-equal? '("C-c ^ r is undefined") (conflicts-test:messages-during "C-c ^ r"))
    (test-user:press! "C-c ^ u")
    (check (not (conflicts-test:on? b)))
    (let ([before (conflicts-test:text b)])
      (check-equal? '("C-c ^ u is undefined") (conflicts-test:messages-during "C-c ^ u"))
      (check-equal? before (conflicts-test:text b)))))

(define (summary cs)
  (map (lambda (c) (list (conflicts:conflict-start c) (conflicts:conflict-end c)
                         (map (lambda (s) (list (conflicts:side-label s) (conflicts:side-text s) (conflicts:side-start s) (conflicts:side-end s)))
                              (conflicts:conflict-sides c))))
       cs))

(test "after each edit the conflicts read again around it are those of the whole text: typing in a side, before and after, breaking and mending a marker, joining two, undo"
  (let* ([b (fresh! (string-append "top\n" diff3 "middle\n" diff3 "bottom\n"))]
         [same! (lambda () (check-equal? (summary (conflicts:document-conflicts (buffers:document b))) (summary (conflicts:conflicts b))))]
         [at (lambda (line) (max 1 (document:line-start (buffers:document b) line)))])
    (same!)
    (for-each
      (lambda (edit) (edit) (same!) (test-user:press! "C-f"))
      (list (lambda () (buffers:insert! b (+ (at 4) 2) "typed "))
            (lambda () (buffers:insert! b (at 1) "first\n"))
            (lambda () (buffers:insert! b (at 25) "after\n"))
            (lambda () (buffers:replace! b (at 9) (+ (at 9) 1) ""))
            (lambda () (buffers:insert! b (at 9) ">"))
            (lambda () (buffers:replace! b (at 13) (at 15) ""))
            (lambda () (buffers:replace! b (at 3) (at 3) "<<<<<<< stray\n"))
            (lambda () (buffers:replace! b (at 3) (at 4) ""))))
    (let loop ([n 8]) (when (> n 0) (test-user:press! "C-/") (same!) (loop (- n 1))))))

(test "a begin marker no end marker closes, before a conflict, hides it not"
  (let ([b (fresh! (string-append "<<<<<<< stray\na\n" merged))])
    (check-equal? '((("HEAD" "other") ("two-mine\n3\n4\nfive-mine\n" "two-other\n3\n4\nfive-other\n") #f)) (sides b))))

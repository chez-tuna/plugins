(import (tuna) (hooks) (test) (test-runner) (test-user) (ask) (buffers) (document) (files) (layout) (layout-split) (views) (options)
        (editing) (undo) (echo-area) (conflicts) (conflicts-test) (layout-split-test parts))

(define diff3 (string-append "1\n<<<<<<< HEAD\ntwo-mine\n||||||| be86ecd\n2\n=======\ntwo-other\n>>>>>>> other\n3\n4\n"
                             "<<<<<<< HEAD\nfive-mine\n||||||| be86ecd\n5\n=======\nfive-other\n>>>>>>> other\n6\n"))

(define (shape) (layout-split-test/parts:outline))

(define (named name) (or (buffers:find name) (buffers:make name (string-append name "\n"))))

;; The owner's arrangement: a sidebar at the left, the echo area below,
;; and two views side by side in the user's region.
(layout:display-buffer (named "*explorer*") (layout-split:display-at-side (layout:direction left) 50 '(columns 30) '((unsplittable . #t) (dedicated . #t))))

(define %files 0)

(define (fresh! text)
  (set! %files (+ %files 1))
  (let ([name (format "m~a.txt" %files)])
    (let ([b (conflicts-test:visit! name text #t)])
      (cons name b))))

(define (view-of b) (find (lambda (v) (eq? (views:buffer v) b)) (layout:views)))

(define (side name label) (buffers:find (string-append "*merge: " name " " label "*")))

(define (side-text name label) (conflicts-test:text (side name label)))

(define (side-view-of name label) (let ([s (side name label)]) (and s (view-of s))))

(define (string-contains s part)
  (let loop ([i 0]) (and (<= (+ i (string-length part)) (string-length s)) (or (string=? part (substring s i (+ i (string-length part)))) (loop (+ i 1))))))

(define started '())
(define ended '())
(hooks:add! conflicts:merge-view-started (lambda (b) (set! started (cons (buffers:name b) started))))
(hooks:add! conflicts:merge-view-ended (lambda (b) (set! ended (cons (buffers:name b) ended))))

(define %answers '())
(options:set! ask:y-or-n-reader (lambda (q) (set! %answers (cons q %answers)) #f))

(test "the merge view zooms the file's view, puts the sides side by side in a region above it and the base in a region right of it, the sidebar and echo area staying; q gives back the layout"
  (let* ([f (fresh! diff3)] [name (car f)] [b (cdr f)])
    (layout-split:split-view! (layout:selected-view) 'row (named "notes"))
    (layout:select! (view-of b))
    (let ([before (shape)] [file-view (view-of b)])
      (test-user:press! "C-c ^ E")
      (check-equal? file-view (layout:zoomed-view))
      (check-equal? file-view (layout:selected-view))
      (check-equal? (list name "HEAD" "other" "be86ecd")
                    (list (buffers:name b) (and (side name "HEAD") "HEAD") (and (side name "other") "other") (and (side name "be86ecd") "be86ecd")))
      (check-equal? `(layout:region
                       (column
                         (row (layout:region "*explorer*")
                              (column (layout:region (row ,(string-append "*merge: " name " HEAD*") ,(string-append "*merge: " name " other*")))
                                      (row (layout:region (row ,name "notes"))
                                           (layout:region ,(string-append "*merge: " name " be86ecd*")))))
                         (layout:region " *Echo Area*")))
                    (shape))
      (check-equal? "1\ntwo-mine\n3\n4\nfive-mine\n6\n" (side-text name "HEAD"))
      (check-equal? "1\ntwo-other\n3\n4\nfive-other\n6\n" (side-text name "other"))
      (check-equal? "1\n2\n3\n4\n5\n6\n" (side-text name "be86ecd"))
      (check (buffers:read-only? (side name "HEAD")))
      (check-equal? (list name) started)
      (let ([during (shape)])
        (test-user:press! "C-c ^ |")
        (check-equal? file-view (layout:zoomed-view))
        (check-equal? `(layout:region (column ,(string-append "*merge: " name " HEAD*") ,(string-append "*merge: " name " other*")))
                      (cadr (caddr (cadr (cadr (shape))))))
        (test-user:press! "C-c ^ |")
        (check-equal? during (shape))
        (test-user:press! "C-c ^ /")
        (check-equal? #f (side-view-of name "be86ecd"))
        (test-user:press! "C-c ^ /")
        (check-equal? during (shape)))
      (check-equal? file-view (layout:zoomed-view))
      (test-user:press! "C-c ^ q")
      (check-equal? '() %answers)
      (check-equal? before (shape))
      (check-equal? #f (layout:zoomed-view))
      (check-equal? #f (side name "HEAD"))
      (check-equal? (list name) ended))))

(test "a zoom the user made stays through the merge view and after it"
  (let* ([f (fresh! diff3)] [name (car f)] [b (cdr f)])
    (layout-split:split-view! (layout:selected-view) 'row (named "notes2"))
    (layout:select! (view-of b))
    (test-user:press! "C-x 1")
    (let ([file-view (layout:zoomed-view)])
      (check-equal? (view-of b) file-view)
      (test-user:press! "C-c ^ E")
      (check-equal? file-view (layout:zoomed-view))
      (test-user:press! "C-c ^ q")
      (check-equal? file-view (layout:zoomed-view))
      (test-user:press! "C-x 1"))))

(test "C-c ^ n and p move every view to a conflict; past the last, No next conflict and nothing moves"
  (let* ([f (fresh! diff3)] [name (car f)] [b (cdr f)])
    (test-user:press! "C-c ^ E")
    (test-user:press! "C-c ^ n")
    (check-equal? 11 (conflicts-test:point-line b))
    (check-equal? 5 (document:line (buffers:document (side name "HEAD")) (views:point (side-view-of name "HEAD"))))
    (check-equal? 5 (document:line (buffers:document (side name "be86ecd")) (views:point (side-view-of name "be86ecd"))))
    (check-equal? '("No next conflict") (conflicts-test:messages-during "C-c ^ n"))
    (check-equal? 11 (conflicts-test:point-line b))
    (test-user:press! "C-c ^ p")
    (check-equal? 2 (conflicts-test:point-line b))
    (test-user:press! "C-c ^ q")))

(test "C-c ^ u and l take a side, C-c ^ + both without the base, C-c ^ r puts the conflict back; a taken conflict's region loses its face in the sides"
  (let* ([f (fresh! diff3)] [name (car f)] [b (cdr f)])
    (test-user:press! "C-c ^ E")
    (test-user:press! "C-c ^ +")
    (check-equal? "1\ntwo-mine\ntwo-other\n3\n4\n" (substring (conflicts-test:text b) 0 25))
    (test-user:press! "C-c ^ r")
    (check-equal? diff3 (conflicts-test:text b))
    (test-user:press! "C-c ^ l")
    (check-equal? "1\ntwo-other\n3\n4\n" (substring (conflicts-test:text b) 0 16))
    (check-equal? '() (filter (lambda (span) (assq 'face (caddr span)))
                              (buffers:spans (car (buffers:layers (side name "HEAD"))) 0 8)))
    (test-user:press! "C-c ^ q")
    (check-equal? (list (string-append "Conflict resolution finished; save " name "? ")) %answers)
    (set! %answers '())
    (check (buffers:modified? b))))

(test "in a side view, n moves every view, a and b take a side, a Take button takes its side, and q ends asking to save"
  (let* ([f (fresh! diff3)] [name (car f)] [b (cdr f)] [result-line (lambda () (conflicts-test:line-of b (views:point (view-of b))))])
    (test-user:press! "C-c ^ E")
    (layout:select! (side-view-of name "other"))
    (check (buffers:with-buffer (side name "other") (conflicts:merge-side-mode)))
    (test-user:press! "n")
    (check-equal? 11 (result-line))
    (test-user:press! "a")
    (check-equal? "1\n<<<<<<< HEAD\n" (substring (conflicts-test:text b) 0 15))
    (check (string-contains (conflicts-test:text b) "4\nfive-mine\n6\n"))
    (test-user:press! "p")
    (test-user:press! "b")
    (check-equal? "1\ntwo-other\n3\n4\nfive-mine\n6\n" (conflicts-test:text b))
    (layout:select! (view-of b))
    (test-user:press! "C-/")
    (check-equal? "1\n<<<<<<< HEAD\n" (substring (conflicts-test:text b) 0 15))
    (test-user:click-element! (car (filter (lambda (e) (equal? "Take" (test-user:element-text e)))
                                           (apply append (map (lambda (e) (test-user:elements e "ui-button"))
                                                              (test-user:elements (test-user:screen) "conflicts-buttons"))))))
    (check-equal? "1\ntwo-mine\n3\n" (substring (conflicts-test:text b) 0 13))
    (test-user:press! "C-c ^ q")
    (check-equal? 1 (length %answers))
    (set! %answers '())))

(test "killing the file buffer ends the merge view; with no conflicts it raises No conflicts"
  (let* ([f (fresh! diff3)] [name (car f)] [b (cdr f)])
    (test-user:press! "C-c ^ E")
    (set! ended '())
    (buffers:set-modified! b #f)
    (buffers:kill! b)
    (test-user:settle)
    (check-equal? (list name) ended)
    (check-equal? #f (side name "HEAD")))
  (fresh! "a\n")
  (check-equal? '("No conflicts")
                (map condition-message (test-runner:reports-during (lambda () (conflicts-test:run! conflicts:merge-view))))))


;; A marker style of three sides, as a version control system other
;; than git writes: (((((((, then each side after a ------- line, )))))))
(define (three-sides doc start end)
  (let* ([text (document:text doc)] [offset 1]
         [find-from (lambda (part from) (let loop ([i from]) (and (<= (+ i (string-length part)) (string-length text))
                                                                (if (string=? part (substring text i (+ i (string-length part)))) i (loop (+ i 1))))))]
         [open (find-from "(((((((\n" 0)])
    (if (and open (>= (+ open offset) start) (< (+ open offset) end))
        (let* ([s1 (+ open 8)] [m1 (find-from "-------\n" s1)] [s2 (+ m1 8)] [m2 (find-from "-------\n" s2)] [s3 (+ m2 8)]
               [close (find-from ")))))))\n" s3)]
               [side (lambda (label from to) (conflicts:side label (substring text from to) (+ from offset) (+ to offset)))])
          (list (conflicts:conflict (+ open offset) (+ close 8 offset)
                                    (list (side "one" s1 m1) (side "two" s2 m2) (side "three" s3 close)) #f)))
        '())))

(test "a conflict of three sides shows three side views; a in a side's view takes that side, b the last, + every side"
  (hooks:add! conflicts:parsers three-sides 10)
  (let* ([f (fresh! "top\n(((((((\nA\n-------\nB\n-------\nC\n)))))))\nend\n")] [name (car f)] [b (cdr f)])
    (test-user:press! "C-c ^ E")
    (check-equal? (list "top\nA\nend\n" "top\nB\nend\n" "top\nC\nend\n")
                  (map (lambda (l) (side-text name l)) '("one" "two" "three")))
    (check (and (side-view-of name "one") (side-view-of name "two") (side-view-of name "three")))
    (layout:select! (side-view-of name "two"))
    (check-equal? 2 (document:line (buffers:document (side name "two")) (views:point (side-view-of name "two"))))
    (test-user:press! "a")
    (check-equal? "top\nB\nend\n" (conflicts-test:text b))
    (test-user:press! "r")
    (test-user:press! "b")
    (check-equal? "top\nC\nend\n" (conflicts-test:text b))
    (test-user:press! "r")
    (test-user:press! "+")
    (check-equal? "top\nA\nB\nC\nend\n" (conflicts-test:text b))
    (test-user:press! "q")
    (set! %answers '())
    (check-equal? #f (side name "two")))
  (hooks:remove! conflicts:parsers three-sides))

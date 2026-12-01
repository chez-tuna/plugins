(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (layout-tabs) (views) (buffers) (document) (tables)
        (layout-split-test parts))

(define atom layout-split-test/parts:atom)
(define named layout-split-test/parts:named)
(define outline layout-split-test/parts:outline)
(define set-parts! layout-split-test/parts:set-parts!)

(define (name-of d) (if (vector? d) (cdr (assq 'buffer (vector-ref d 1))) (cons (car d) (map name-of (cddr d)))))

(define (shape) (name-of (layout-split-test/parts:tree)))

(define placements
  (list (cons "*echo*" (layout-split:display-at-side (layout:direction down) 90 'content '((locked . #t))))
        (cons "*explorer*" (layout-split:display-at-side (layout:direction left) 50 '(columns 30)))
        (cons "*outline*" (layout-split:display-at-side (layout:direction right) 60 '(columns 24)))))

(define (permutations l)
  (if (null? l)
      '(())
      (apply append (map (lambda (x) (map (lambda (p) (cons x p)) (permutations (remove x l)))) l))))

(define (start!)
  (set-parts! (layout-split:container '((direction . row)) (atom (views:make (named "notes.org"))) (atom (views:make (named "*pi*")))))
  (layout:select! (car (layout:views))))

(define (place-all! order)
  (for-each (lambda (p) ((cdr p) (named (car p)))) order)
  (shape))

(define user '(layout:region (layout:region (layout-split:container "notes.org" "*pi*"))))

(define all-placed
  '(layout:region
     (layout-split:container
       (layout-split:container (layout:region "*explorer*") (layout:region (layout-split:container "notes.org" "*pi*")) (layout:region "*outline*"))
       (layout:region "*echo*"))))

(test "parts placed at the sides make one tree whatever the order, by depth, and removing them in any order gives back the user's windows"
  (for-each
    (lambda (order)
      (start!)
      (check-equal? all-placed (place-all! order)))
    (permutations placements))
  (for-each
    (lambda (order)
      (start!)
      (place-all! placements)
      (for-each (lambda (p) (layout:delete-part! (layout:region-of (layout:find-view (named (car p)))))) order)
      (check-equal? user (shape)))
    (permutations placements)))

(test "a part placed deeper goes nearer the edge, and of two at one depth on one side the later sits nearer it"
  (start!)
  (place-all! placements)
  ((layout-split:display-at-side (layout:direction down) 100 'content) (named "*minibuffer*"))
  ((layout-split:display-at-side (layout:direction left) 50 '(columns 20)) (named "*bookmarks*"))
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout-split:container (layout:region "*bookmarks*") (layout:region "*explorer*")
                      (layout:region (layout-split:container "notes.org" "*pi*")) (layout:region "*outline*"))
                    (layout:region "*echo*") (layout:region "*minibuffer*")))
                (shape)))

(define (names-at side)
  (map (lambda (n) (buffers:name (views:buffer (layout:part-view n)))) (layout-split:parts-at-side side)))

(test "parts-at-side gives the parts placed at a side, by the walk the action makes, the one nearest the screen's edge first"
  (start!)
  (place-all! placements)
  ((layout-split:display-at-side (layout:direction down) 100 'content) (named "*minibuffer*"))
  ((layout-split:display-at-side (layout:direction left) 50 '(columns 20)) (named "*bookmarks*"))
  (check-equal? '(("*bookmarks*" "*explorer*") ("*outline*") ("*minibuffer*" "*echo*") ())
                (map names-at (list (layout:direction left) (layout:direction right) (layout:direction down) (layout:direction up))))
  (check-equal? '(50 50) (map (lambda (n) (document:node-attribute n 'depth #f)) (layout-split:parts-at-side (layout:direction left))))
  (check-raises (test-runner:raised-with 'layout-split:parts-at-side "not a direction") (layout-split:parts-at-side 'north)))

(test "a part the user moved stays at its side for parts-at-side, and a split holding a placed part counts as one"
  (start!)
  (place-all! placements)
  (layout:select! (layout:find-view (named "*explorer*")))
  (layout-split:split-view! (layout:selected-view) (layout-split:direction column))
  (check-equal? '(1 "*explorer*") (let ([ps (layout-split:parts-at-side (layout:direction left))])
                                    (list (length ps) (buffers:name (views:buffer (layout:part-view (car ps))))))))

(test "the user's windows are the region placed at no side that the walk reaches through splits; a region made inside tabs is never taken for them"
  (let ([t1 (views:make (named "notes.org"))] [t2 (views:make (named "*pi*"))])
    (set-parts! (layout-tabs:container '() (atom t1) (layout:region '() (atom t2))))
    (layout:select! t1)
    ((layout-split:display-at-side (layout:direction down) 90 'content) (named "*echo*"))
    (check-equal? '(layout:region (layout-split:container (layout:region (layout-tabs:container "notes.org" (layout:region "*pi*"))) (layout:region "*echo*")))
                  (shape))))

(test "a placed part keeps its size; a plugin may split it, and the new view is not placed, so a display may choose it"
  (let ([t1 (views:make (named "notes.org"))])
    (set-parts! (atom t1))
    (layout:select! t1)
    (let ([echo ((layout-split:display-at-side (layout:direction down) 90 'content) (named "*echo*"))])
      (layout:select! echo)
      (layout-split:split-view! echo (layout-split:direction row))
      (check-equal? '(layout:region (layout-split:container (layout:region "notes.org") (layout:region (layout-split:container "*echo*" "*echo*")))) (shape))
      (let ([shown (layout:use-other-view (named "mail"))])
        (check-equal? "mail" (layout-split-test/parts:name-of shown))
        (check (not (eq? shown echo)))
        (check-equal? '("notes.org" "*echo*" "mail") (map layout-split-test/parts:name-of (layout:views)))))))

(test "a plugin removes its part with delete-part!, of the view when its region is locked, as the page's on-unload example does, else of the region, and the layout is what it was before the part came"
  (start!)
  (let ([before (layout-split-test/parts:tree)] [echo-buffer (named " *Echo Area*")])
    (layout:display-buffer echo-buffer (layout-split:display-at-side (layout:direction down) 90 'content '((locked . #t))))
    (let ([x (layout:display-buffer (named "*explorer*") (layout-split:display-at-side (layout:direction left) 50 '(columns 30)))])
      (layout:delete-part! (layout:region-of x)))
    (let ([v (layout:find-view echo-buffer)])
      (when v (layout:delete-part! (layout:view-node v))))
    (check-equal? before (layout-split-test/parts:tree))))

(define (explorer? b) (string=? (buffers:name b) "*explorer*"))

(test "a display rule sends a part elsewhere; find-view finds a view shown or hidden, which the action reuses, where reuse-view sees only those shown"
  (start!)
  (tables:set! layout:display-rules explorer? (layout-split:display-at-side (layout:direction right) 50 '(columns 30)))
  (let ([x (layout:display-buffer (named "*explorer*") (layout-split:display-at-side (layout:direction left) 50 '(columns 30)))])
    (check-equal? '(layout:region (layout-split:container (layout:region (layout-split:container "notes.org" "*pi*")) (layout:region "*explorer*"))) (shape))
    (test-user:press! "C-u C-x 1")
    (check-equal? '("notes.org") (map layout-split-test/parts:name-of (layout:views)))
    (check (eq? x (layout:find-view (views:buffer x))))
    (check-equal? #f (layout:reuse-view (views:buffer x)))
    (check (eq? x ((layout-split:display-at-side (layout:direction left) 50 '(columns 30)) (views:buffer x))))
    (test-user:press! "C-x 1")
    (check-equal? #f (layout:find-view (named "nowhere"))))
  (tables:remove! layout:display-rules explorer?))

(test "display-at-side checks its arguments"
  (check-raises (test-runner:raised-with 'layout-split:display-at-side "not a direction") (layout-split:display-at-side 'north 50 'content))
  (check-raises (test-runner:raised-with 'layout-split:display-at-side "not a real number") (layout-split:display-at-side (layout:direction left) 'deep 'content))
  (check-raises (test-runner:raised-with 'layout-split:display-at-side "not a fraction, (columns n), (lines n) or content")
                (layout-split:display-at-side (layout:direction left) 50 'big))
  (check-raises (test-runner:raised-with 'layout-split:display-at-side "not an association list of unsplittable, dedicated, other-view and locked")
                (layout-split:display-at-side (layout:direction left) 50 'content '((depth . 3))))
  (check-raises (test-runner:raised-with 'layout-split:display-at-side "not a buffer")
                ((layout-split:display-at-side (layout:direction left) 50 'content) "mail")))

(test "the action runs on the main thread only"
  (let ([result #f])
    (join-task
      (fork-task
        (lambda (restore)
          (set! result (guard (c [(who-condition? c) (list (condition-who c) (condition-message c))]) ((cdar placements) (named "*echo*")))))))
    (check-equal? '(layout:find-view "not on the main thread") result)))

(test "with no rules, display-at-side makes a region that refuses splits, which C-x 0 in its last view deletes; it takes the rules display-in-region takes"
  (start!)
  (let ([x (layout:display-buffer (named "*side*") (layout-split:display-at-side (layout:direction left) 50 '(columns 20)))])
    (check-equal? #t (document:node-attribute (layout:region-of x) 'unsplittable #f))
    (layout:select! x)
    (test-user:press! "C-x 0")
    (check-equal? user (shape)))
  (let ([y (layout:display-buffer (named "*kept*") (layout-split:display-at-side (layout:direction left) 50 '(columns 20) '()))])
    (check-equal? #f (document:node-attribute (layout:region-of y) 'unsplittable #f))
    (layout:delete-part! (layout:region-of y)))
  (for-each
    (lambda (rules)
      (check-raises (test-runner:raised-with 'layout-split:display-at-side "not an association list of unsplittable, dedicated, other-view and locked")
                    (layout-split:display-at-side (layout:direction left) 50 '(columns 20) rules))
      (check-raises (test-runner:raised-with 'layout:display-in-region "not an association list of unsplittable, dedicated, other-view and locked")
                    (layout:display-in-region rules layout:reuse-view)))
    '(((title . "x")) ((size . content)) ((locked . yes)) (locked)))
  (check (procedure? (layout:display-in-region '((locked . #t) (other-view . #f)) layout:reuse-view))))

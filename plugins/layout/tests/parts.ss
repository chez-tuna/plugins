(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (views) (buffers) (document) (commands) (options)
        (layout-test parts) (layout-test boxes))

(define notes (buffers:make "notes" "one\ntwo\nthree\n"))
(define mail (buffers:make "mail" "Dear Harpo,\n"))

(define (fresh b) (views:make b))

(define (doc) (buffers:document layout:buffer))

(define (node-at i) (document:token (doc) i))

(define (on-thread thunk)
  (let ([result #f])
    (join-task
      (fork-task
        (lambda (restore)
          (set! result (guard (c [(and (who-condition? c) (message-condition? c)) (list (condition-who c) (condition-message c))])
                         (thunk))))))
    result))

(define (start-with-echo!)
  (let ([a (fresh notes)] [b (fresh mail)] [c (fresh notes)])
    (layout-test/parts:set-parts!
      (layout-split:container '((direction . row)) (layout-test/parts:atom a)
        (layout-test/boxes:box '() (layout-test/parts:atom b) (layout-test/parts:atom c))))
    (let ([echo (layout-test/parts:place-echo! (buffers:make (buffers:free-name "*Echo*") ""))])
      (test-user:settle)
      (values a b c echo))))

(test "the user's commands refuse to delete a locked part, and delete-part! refuses the root and what is not a node"
  (let-values ([(a b c echo) (start-with-echo!)])
    (layout:select! echo)
    (check-equal? '((layout:delete-view "a locked part"))
                  (test-runner:shown-reports-during (lambda () (commands:run layout:delete-view))))
    (check-raises (test-runner:raised-with 'layout:delete-part! "the root") (layout:delete-part! (node-at 0)))
    (check-raises (test-runner:raised-with 'layout:delete-part! "not a node") (layout:delete-part! 'node))
    (check-equal? '(#f #f #f #f) (map (lambda (v) (layout:deletion-refusal (layout:view-node v))) (list a b c echo)))
    (check-equal? "the root" (layout:deletion-refusal (node-at 0)))
    (check-raises (test-runner:raised-with 'layout:deletion-refusal "not a node") (layout:deletion-refusal 'node))))

(test "deleting the selected view selects its region's view selected most recently, and a container left empty goes"
  (let-values ([(a b c echo) (start-with-echo!)])
    (layout:select! b)
    (layout:select! a)
    (layout:select! c)
    (layout:delete-part! (layout:view-node c))
    (check (eq? a (layout:selected-view)))
    (layout:delete-part! (layout:view-node b))
    (check-equal? (list 'layout:region (list 'layout-split:container '(layout:region "notes") (list 'layout:region (buffers:name (views:buffer echo)))))
                  (layout-test/parts:outline))
    (check (eq? a (layout:selected-view)))))

(test "a region the user may split keeps its part: its last view cannot be deleted, by code or by C-x 0"
  (let-values ([(a b c echo) (start-with-echo!)])
    (layout:delete-part! (layout:view-node b))
    (layout:delete-part! (layout:view-node c))
    (layout:select! a)
    (check-equal? "the last view of its region" (layout:deletion-refusal (layout:view-node a)))
    (check-raises (test-runner:raised-with 'layout:delete-part! "the last view of its region")
                  (layout:delete-part! (layout:view-node a)))
    (check-equal? '((layout:delete-view "the last view of its region"))
                  (test-runner:shown-reports-during (lambda () (commands:run layout:delete-view))))))

(test "removing the last view of a locked region removes the region, its split collapses, and views whose atoms left are dropped when the batch ends"
  (let*-values ([(a b c echo) (start-with-echo!)] [(ids) (map views:id (list a b c echo))])
    (layout:delete-part! (layout:view-node b))
    (layout:delete-part! (layout:view-node c))
    (layout:delete-part! (layout:view-node echo))
    (check-equal? '(layout:region (layout:region "notes")) (layout-test/parts:outline))
    (test-user:settle)
    (check-equal? (list a #f #f #f) (map views:find ids))))

(test "a part's title is its title attribute, else its view's buffer name, else its focused child's title"
  (let ([a (fresh notes)] [titled (fresh mail)])
    (layout-test/parts:set-parts!
      (layout-split:container '((title . "work")) (layout-test/parts:atom a) (layout-test/parts:atom titled '(title . "letters"))))
    (check-equal? "letters" (layout:part-title (layout:view-node titled)))
    (check-equal? "work" (layout:part-title (node-at 2)))
    (layout:select! titled)
    (check-equal? "notes" (layout:part-title (layout:view-node a)))
    (check-equal? "work" (layout:part-title (node-at 0)))
    (layout-test/parts:set-parts! (layout-split:container '() (layout-test/parts:atom a) (layout-test/parts:atom titled)))
    (layout:select! titled)
    (check-equal? "mail" (layout:part-title (node-at 2)))
    (layout:select! a)
    (check-equal? "notes" (layout:part-title (node-at 2)))))

(test "a view atom with no title takes layout:view-title read in its view, as its buffer sets it, before the buffer's name"
  (let* ([panel (buffers:make (buffers:free-name " *panel*") "files\n")] [v (fresh panel)] [a (fresh notes)])
    (buffers:with-buffer panel (options:set-local! layout:view-title "Files"))
    (layout-test/parts:set-parts! (layout-split:container '() (layout-test/parts:atom a) (layout-test/parts:atom v)))
    (check-equal? "Files" (layout:part-title (layout:view-node v)))
    (check-equal? "notes" (layout:part-title (layout:view-node a)))
    (layout:set-part-attribute! (layout:view-node v) 'title "Explorer")
    (check-equal? "Explorer" (layout:part-title (layout:view-node v)))))

(test "each kind's check refuses an edit that would leave the layout malformed"
  (let ([a (fresh notes)] [b (fresh mail)])
    (layout-test/parts:set-parts! (layout-split:container '() (layout-test/parts:atom a) (layout-test/parts:atom b)))
    (let ([before (layout-test/parts:tree)] [refused? (lambda (e) (buffers:refused? e))])
      (check-raises (lambda (e) (and (message-condition? e) (string=? "the content does not fit here" (condition-message e))))
                    (buffers:replace! layout:buffer 2 2 "text"))
      (check-raises refused? (buffers:replace! layout:buffer 2 2 '(buffers:text () "text")))
      (check-raises refused? (buffers:replace! layout:buffer 2 2 (views:view '((buffer . "notes")))))
      (check-raises refused? (buffers:replace! layout:buffer 2 2 (layout-split:container '())))
      (check-raises refused? (buffers:replace! layout:buffer 1 (- (document:length (doc)) 1) ""))
      (check-raises refused? (buffers:replace! layout:buffer 2 2 (layout-test/parts:atom a)))
      (check-raises refused? (layout-test/parts:set-parts! (layout-split:container '() (layout-test/parts:atom a) (layout-test/parts:atom a))))
      (check-raises refused?
        (buffers:replace! layout:buffer 1 (- (document:length (doc)) 1)
          (document:from-datum (layout-test/parts:atom a) (layout-test/parts:atom b))))
      (check-raises refused?
        (layout-test/parts:set-parts!
          (layout-split:container '() (layout:region '() (layout-test/parts:atom a) (layout-test/parts:atom b)))))
      (check-equal? before (layout-test/parts:tree))
      (layout-test/parts:set-parts!
        (layout-split:container '() (layout:region '() (layout:region '() (layout-test/parts:atom a))) (layout-test/parts:atom b)))
      (check-equal? (layout-test/parts:screen-outline '(layout-split:container (layout:region (layout:region "notes")) "mail"))
                    (layout-test/parts:outline)))))

(test "the layout buffer is never killed"
  (check-equal? #f (buffers:kill! layout:buffer))
  (check (buffers:live? layout:buffer))
  (check-equal? #f (buffers:kill! layout:popups-buffer)))

(test "a kind whose neighbour clause names a part that is not its child raises"
  (let ([a (fresh notes)] [d (fresh mail)])
    (layout-test/parts:set-parts!
      (layout-split:container '((direction . row)) (layout-test/parts:atom a) (layout-test/boxes:stray '() (layout-test/parts:atom d))))
    (check-raises (test-runner:raised-with 'layout:neighbour "a kind's neighbour is not a child of its container")
                  (layout:neighbour d (layout:direction left)))))

(test "a part removed by one edit and put back by another in the same batch keeps its view"
  (let ([a (fresh notes)] [b (fresh mail)])
    (layout-test/parts:set-parts! (layout-split:container '((direction . column)) (layout-test/parts:atom a) (layout-test/parts:atom b)))
    (test-user:settle)
    (let ([e (buffers:replace! layout:buffer 3 4 "")])
      (buffers:splice! layout:buffer 3 3 (buffers:edit-removed e)))
    (test-user:settle)
    (check (eq? a (car (layout:views))))))

(test "a view dropped with its part comes back as a new view, numbered as its atom, when its atom is put back"
  (let ([a (fresh notes)] [b (fresh mail)])
    (layout-test/parts:set-parts! (layout-split:container '((direction . column)) (layout-test/parts:atom a) (layout-test/parts:atom b)))
    (layout:select! a)
    (test-user:settle)
    (let ([id (views:id a)] [e (buffers:replace! layout:buffer 3 4 "")])
      (test-user:settle)
      (check-equal? #f (views:find id))
      (check (eq? b (layout:selected-view)))
      (buffers:splice! layout:buffer 3 3 (buffers:edit-removed e))
      (test-user:settle)
      (let ([back (views:find id)])
        (check (views:view? back))
        (check (not (eq? back a)))
        (check-equal? (list back b) (layout:views))
        (check-equal? "notes" (buffers:name (views:buffer back)))))))

(test "set-part-attribute! sets or removes one attribute of a part, keeping the others, and checks its arguments"
  (let ([a (fresh notes)] [b (fresh mail)])
    (layout-test/parts:set-parts!
      (layout-split:container '((direction . row)) (layout-test/parts:atom a '(weight . 2)) (layout-test/parts:atom b)))
    (layout:set-part-attribute! (layout:view-node a) 'title "first")
    (check-equal? '((weight . 2) (title . "first")) (cddr (layout-test/parts:attributes-of a)))
    (let ([version (buffers:version layout:buffer)])
      (layout:set-part-attribute! (layout:view-node a) 'title "first")
      (check-equal? version (buffers:version layout:buffer)))
    (layout:set-part-attribute! (layout:view-node a) 'title #f)
    (check-equal? '((weight . 2)) (cddr (layout-test/parts:attributes-of a)))
    (layout:set-part-attribute! (node-at 2) 'title "split")
    (check-equal? "split" (layout:part-title (node-at 2)))
    (check-raises (test-runner:raised-with 'layout:set-part-attribute! "not a symbol")
                  (layout:set-part-attribute! (layout:view-node a) "title" "x"))
    (check-raises (lambda (e) (and (who-condition? e) (eq? 'layout:set-part-attribute! (condition-who e))))
                  (layout:set-part-attribute! 'node 'title "x"))
    (check-raises (test-runner:raised-with 'layout:set-part-attribute! "not plain data")
                  (layout:set-part-attribute! (layout:view-node a) 'title (lambda () 1)))))

(test "region-of gives a view's region, and takes a view; keeps-history? tells a region that keeps a window history"
  (let ([a (fresh notes)])
    (layout-test/parts:set-parts! (layout-test/parts:atom a))
    (check-equal? 1 (document:node-start (layout:region-of a)))
    (check-raises (test-runner:raised-with 'layout:region-of "not a view or a part") (layout:region-of 'notes))
    (check (layout:keeps-history? (layout:region-of a)))
    (check (not (layout:keeps-history? (node-at 0))))
    (check-raises (test-runner:raised-with 'layout:keeps-history? "not a region of the layout") (layout:keeps-history? (layout:view-node a)))))

(test "layout's procedures run on the main thread only"
  (check-equal? '(layout:selected-view "not on the main thread") (on-thread layout:selected-view))
  (check-equal? '(layout:screen "not on the main thread") (on-thread (lambda () (layout:screen (test-user:client)))))
  (let ([v (layout:selected-view)])
    (check-equal? '(layout:select! "not on the main thread") (on-thread (lambda () (layout:select! v)))))
  (check-equal? '(layout:views "not on the main thread") (on-thread layout:views)))

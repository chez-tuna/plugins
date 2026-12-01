(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (layout-tabs) (views) (buffers) (document) (commands)
        (layout-test parts))

(define named layout-test/parts:named)
(define atom layout-test/parts:atom)
(define names layout-test/parts:names)
(define selected-name layout-test/parts:selected-name)

(define notes #f)
(define pi #f)
(define echo #f)
(define explorer #f)

(define (start!)
  (set! notes (views:make (named "notes.org")))
  (set! pi (views:make (named "*pi*")))
  (layout-test/parts:set-parts! (layout-split:container '((direction . row)) (atom notes) (atom pi)))
  (layout:select! notes)
  (set! echo (layout-test/parts:place-echo! (named " *Echo Area*")))
  (set! explorer (layout:display-buffer (named "*explorer*")
                   (layout-split:display-at-side (layout:direction left) 50 '(columns 30) '((unsplittable . #t))))))

(define (classes-of client class)
  (map layout-test/parts:class-names (test-user:elements (test-user:screen client) class)))

(test "placing parts at the sides puts each in a region of its own beside the user's region"
  (start!)
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout-split:container (layout:region "*explorer*") (layout:region (layout-split:container "notes.org" "*pi*")))
                    (layout:region " *Echo Area*")))
                (layout-test/parts:outline))
  (check-equal? '("*explorer*" "notes.org" "*pi*" " *Echo Area*") (names))
  (check (eq? (layout:region-of notes) (layout:region-of pi)))
  (check (not (eq? (layout:region-of explorer) (layout:region-of notes))))
  (check-equal? 50 (document:node-attribute (layout:region-of explorer) 'depth #f)))

(test "each part's element carries the classes kinds draw by, and outside a draw part-class gives none"
  (start!)
  (test-user:settle)
  (let ([c (test-user:client)])
    (check-equal? '(("layout-region" "focus-path") ("layout-region" "placed") ("layout-region" "focus-path") ("layout-region" "placed" "locked"))
                  (classes-of c "layout-region"))
    (check-equal? '(("split" "column" "frame" "focus-path") ("split" "row" "frame" "focus-path") ("split" "row" "focus-path"))
                  (classes-of c "split"))
    (check-equal? '(("layout-view") ("layout-view" "selected") ("layout-view") ("layout-view" "locked"))
                  (classes-of c "layout-view")))
  (check-equal? #f (layout:part-class (layout:view-node notes))))

(test "C-x 1 fills the selected view's region with it and keeps the parts outside; again shows everything; nothing is deleted"
  (start!)
  (test-user:press! "C-x 1")
  (check-equal? '("*explorer*" "notes.org" " *Echo Area*") (names))
  (check (eq? notes (layout:zoomed-view)))
  (test-user:press! "C-x 1")
  (check-equal? '("*explorer*" "notes.org" "*pi*" " *Echo Area*") (names))
  (check-equal? #f (layout:zoomed-view)))

(test "C-u C-x 1 fills the screen, M-2 C-x 1 fills the region two out, at most the root"
  (start!)
  (test-user:press! "C-u C-x 1")
  (check-equal? '("notes.org") (names))
  (test-user:press! "C-x 1")
  (test-user:press! "M-2 C-x 1")
  (check-equal? '("notes.org") (names))
  (test-user:press! "C-x 1")
  (layout:zoom '(4))
  (check-equal? '("notes.org") (names))
  (layout:zoom #f)
  (check-equal? '("*explorer*" "notes.org" "*pi*" " *Echo Area*") (names)))

(test "selecting a view the zoom shows keeps it, one it hides ends it; in a region showing one view C-x 1 refuses"
  (start!)
  (test-user:press! "C-x 1")
  (layout:select! explorer)
  (check-equal? '("*explorer*" "notes.org" " *Echo Area*") (names))
  (check (eq? notes (layout:zoomed-view)))
  (layout:select! pi)
  (check-equal? '("*explorer*" "notes.org" "*pi*" " *Echo Area*") (names))
  (check-equal? #f (layout:zoomed-view))
  (layout:select! explorer)
  (check-equal? '((layout:zoom "no other views in this region"))
                (test-runner:shown-reports-during (lambda () (test-user:press! "C-x 1"))))
  (check-equal? #f (layout:zoomed-view)))

(test "a view added to the zoomed region, as C-x 3 adds one, ends the zoom, so the new view shows; one added outside it keeps the zoom"
  (start!)
  (test-user:press! "C-x 1")
  (check-equal? '("*explorer*" "notes.org" " *Echo Area*") (names))
  (test-user:press! "C-x 3")
  (check-equal? #f (layout:zoomed-view))
  (check-equal? '("*explorer*" "notes.org" "notes.org" "*pi*" " *Echo Area*") (names))
  (check (eq? notes (layout:selected-view)))
  (test-user:press! "C-x 1")
  (layout-split:split-view! explorer (layout-split:direction column) (named "outside"))
  (check (eq? notes (layout:zoomed-view)))
  (check-equal? '("*explorer*" "outside" "notes.org" " *Echo Area*") (names))
  (test-user:press! "C-x 1"))

(test "C-x o goes round the selected view's region; from a region outside it the user's region is one stop; the Super moves cross regions"
  (start!)
  (test-user:press! "C-x o")
  (check-equal? "*pi*" (selected-name))
  (test-user:press! "C-x o")
  (check-equal? "notes.org" (selected-name))
  (layout:select! explorer)
  (test-user:press! "C-x o")
  (check-equal? "notes.org" (selected-name))
  (test-user:press! "C-x o")
  (check-equal? "*pi*" (selected-name))
  (test-user:press! "s-<left>")
  (check-equal? "notes.org" (selected-name)))

(test "C-x 2 splits inside the region, and a display from a placed part lands among the user's views"
  (start!)
  (layout:select! pi)
  (test-user:press! "C-x 2")
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout-split:container (layout:region "*explorer*")
                      (layout:region (layout-split:container "notes.org" (layout-split:container "*pi*" "*pi*"))))
                    (layout:region " *Echo Area*")))
                (layout-test/parts:outline))
  (layout:select! explorer)
  (let ([v (layout:use-other-view (named "mail"))])
    (check-equal? "mail" (layout-test/parts:name-of v))
    (check (not (eq? v explorer)))
    (check (eq? (layout:region-of v) (layout:region-of notes)))
    (check-equal? "*explorer*" (layout-test/parts:name-of explorer))))

(test "reset-layout deletes the other views of the selected view's region; from a placed part it deletes nothing"
  (start!)
  (layout:select! pi)
  (test-user:press! "C-x 2")
  (layout:select! notes)
  (commands:run layout:reset-layout)
  (check-equal? '(layout:region
                  (layout-split:container (layout-split:container (layout:region "*explorer*") (layout:region "notes.org"))
                    (layout:region " *Echo Area*")))
                (layout-test/parts:outline))
  (layout:select! explorer)
  (let ([before (layout-test/parts:tree)])
    (commands:run layout:reset-layout)
    (check-equal? before (layout-test/parts:tree))))

(test "alone in its region a view does not zoom, though C-u C-x 1 fills the screen, and C-x 0 never empties a region the user may split"
  (start!)
  (layout:select! notes)
  (layout:delete-part! (layout:view-node pi))
  (check-raises (test-runner:raised-with 'layout:zoom "no other views in this region") (layout:zoom #f))
  (check-equal? '((layout:zoom "no other views in this region"))
                (test-runner:shown-reports-during (lambda () (test-user:press! "C-x 1"))))
  (check-equal? #f (layout:zoomed-view))
  (test-user:press! "C-u C-x 1")
  (check-equal? '("notes.org") (names))
  (test-user:press! "C-x 1")
  (check-equal? '((layout:delete-view "the last view of its region"))
                (test-runner:shown-reports-during (lambda () (test-user:press! "C-x 0"))))
  (check-equal? '("*explorer*" "notes.org" " *Echo Area*") (names)))

(test "C-x 0 in the last view of a region that refuses splits deletes the region, and its split, left holding the user's region alone, collapses"
  (start!)
  (layout:select! explorer)
  (test-user:press! "C-x 0")
  (check-equal? '(layout:region
                  (layout-split:container (layout:region (layout-split:container "notes.org" "*pi*")) (layout:region " *Echo Area*")))
                (layout-test/parts:outline)))

(define work #f)
(define outline #f)
(define shell #f)

(define (start-tabs!)
  (start!)
  (set! work (views:make (named "work")))
  (set! outline (views:make (named "*outline*")))
  (set! shell (views:make (named "*shell*")))
  (set! pi (views:make (named "*pi*")))
  (layout-test/parts:set-screen!
    (layout-split:container '((direction . column))
      (layout-test/parts:yours
        (layout-tabs:container '()
          (atom work '(title . "work"))
          (layout-split:container '((direction . row) (title . "chat"))
            (atom outline '(size columns 24))
            (layout-test/parts:yours (layout-split:container '((direction . row)) (atom pi) (atom shell))))))
      (layout:region '((depth . 90) (size . content) (locked . #t)) (atom echo))))
  (layout:select! pi))

(define (strip-drawn?)
  (test-user:settle)
  (pair? (test-user:elements (test-user:screen) "tabs-strip")))

(test "C-x 1 inside a tab fills the innermost region, keeping the tab strip; M-2 C-x 1 fills the tabs' region, strip and all"
  (start-tabs!)
  (check-equal? '("*outline*" "*pi*" "*shell*" " *Echo Area*") (names))
  (test-user:press! "C-x 1")
  (check-equal? '("*outline*" "*pi*" " *Echo Area*") (names))
  (check (strip-drawn?))
  (test-user:press! "C-x 1")
  (test-user:press! "M-2 C-x 1")
  (check-equal? '("*pi*" " *Echo Area*") (names))
  (check (not (strip-drawn?)))
  (test-user:press! "C-x 1"))

(test "C-x o in a nested region visits its views, then the region around it at its view outside; from beside it the region counts as one view"
  (start-tabs!)
  (test-user:press! "C-x o")
  (check-equal? "*shell*" (selected-name))
  (test-user:press! "C-x o")
  (check-equal? "*outline*" (selected-name))
  (test-user:press! "C-x o")
  (check-equal? "*shell*" (selected-name))
  (layout:select! pi)
  (layout:select! outline)
  (test-user:press! "C-x o")
  (check-equal? "*pi*" (selected-name)))

(test "reset-layout from beside a nested region deletes the region's other views, another tab's included, and keeps the nested region whole"
  (start-tabs!)
  (layout:select! outline)
  (commands:run layout:reset-layout)
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout:region
                      (layout-tabs:container
                        (layout-split:container "*outline*" (layout:region (layout-split:container "*pi*" "*shell*")))))
                    (layout:region " *Echo Area*")))
                (layout-test/parts:outline)))

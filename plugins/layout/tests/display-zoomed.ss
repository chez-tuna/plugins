(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (views) (buffers) (commands) (options) (tables)
        (layout-test parts))

(define named layout-test/parts:named)
(define atom layout-test/parts:atom)
(define names layout-test/parts:names)
(define name-of layout-test/parts:name-of)

(options:set! layout:display-action layout-split:display-pop-up)

(define notes #f)
(define pi #f)
(define explorer #f)

(define (start!)
  (set! notes (views:make (named "notes.org")))
  (set! pi (views:make (named "*pi*")))
  (layout-test/parts:set-parts! (layout-split:container '((direction . row)) (atom notes) (atom pi)))
  (layout:select! notes)
  (set! explorer (layout:display-buffer (named "*explorer*")
                   (layout-split:display-at-side (layout:direction left) 50 '(columns 30) '((unsplittable . #t) (dedicated . #t))))))

(define (status) (named "*status*"))

(define (quit!) (commands:run layout:quit-view))

(define (show-zoomed) (layout:display-buffer (status) layout:display-zoomed))

(test "display-zoomed shows the buffer in the selected view and zooms the view to its region; the parts outside it stay"
  (start!)
  (check (eq? notes (layout:display-zoomed (status))))
  (check-equal? "*status*" (name-of notes))
  (check (eq? notes (layout:zoomed-view)))
  (check-equal? '("*explorer*" "*status*") (names))
  (check (eq? notes (layout:selected-view))))

(test "q on the buffer the action zoomed for ends the zoom: the view shows its previous buffer and the other views show again"
  (start!)
  (show-zoomed)
  (quit!)
  (check-equal? #f (layout:zoomed-view))
  (check-equal? '("*explorer*" "notes.org" "*pi*") (names))
  (check (eq? notes (layout:selected-view))))

(test "a view already showing the buffer is reused and zoomed, and selected, since the zoom hides the selected view"
  (start!)
  (views:set-buffer! pi (status))
  (check (eq? pi (layout:display-zoomed (status))))
  (check (eq? pi (layout:zoomed-view)))
  (check (eq? pi (layout:selected-view)))
  (check-equal? "notes.org" (name-of notes)))

(test "alone in its region the view is not zoomed, and q shows its previous buffer"
  (set! notes (views:make (named "notes.org")))
  (layout-test/parts:set-parts! (atom notes))
  (layout:select! notes)
  (check (eq? notes (layout:display-zoomed (status))))
  (check-equal? #f (layout:zoomed-view))
  (quit!)
  (check-equal? '("notes.org" #f) (list (name-of notes) (layout:zoomed-view))))

(test "from a dedicated region the buffer goes to the view the display action gives, zoomed in its region; q there ends the zoom"
  (start!)
  (layout:select! explorer)
  (let ([v (show-zoomed)])
    (check (memq v (list notes pi)))
    (check (eq? v (layout:zoomed-view)))
    (check (eq? explorer (layout:selected-view)))
    (check-equal? '("*explorer*" "*status*") (names))
    (layout:select! v)
    (quit!)
    (check-equal? #f (layout:zoomed-view))
    (check-equal? '("*explorer*" "notes.org" "*pi*") (names))))

(test "in a view the user zoomed with C-x 1, the zoom is the user's, and q keeps it"
  (start!)
  (layout:zoom #f)
  (show-zoomed)
  (quit!)
  (check (eq? notes (layout:zoomed-view)))
  (check-equal? '("*explorer*" "notes.org") (names)))

(test "a view the display made goes at q, and the zoom there was before the display comes back"
  (start!)
  (layout:zoom #f)
  (layout:select! explorer)
  (let ([v (show-zoomed)])
    (check (not (memq v (list notes pi explorer))))
    (check (eq? v (layout:zoomed-view)))
    (layout:select! v)
    (quit!)
    (check (not (memq v (layout:views))))
    (check (eq? notes (layout:zoomed-view)))
    (check-equal? '("*explorer*" "notes.org") (names))))

(test "a zoom the user ended or made again before q is left as it is"
  (start!)
  (show-zoomed)
  (layout:zoom #f)
  (quit!)
  (check-equal? #f (layout:zoomed-view))
  (layout:switch-to-buffer (status))
  (show-zoomed)
  (layout:zoom #f)
  (layout:zoom #f)
  (quit!)
  (check (eq? notes (layout:zoomed-view)))
  (layout:zoom #f))

(test "a split of the zoomed view ends the zoom, and q then sets none"
  (start!)
  (show-zoomed)
  (layout-split:split-view! notes (layout-split:direction row) (named "diff"))
  (check-equal? #f (layout:zoomed-view))
  (quit!)
  (check-equal? #f (layout:zoomed-view))
  (check-equal? '("*explorer*" "notes.org" "diff" "*pi*") (names)))

(test "q on another buffer of the zoomed view keeps the zoom; q on the buffer it was zoomed for ends it"
  (start!)
  (show-zoomed)
  (layout:switch-to-buffer (named "other"))
  (quit!)
  (check-equal? "*status*" (name-of notes))
  (check (eq? notes (layout:zoomed-view)))
  (quit!)
  (check-equal? #f (layout:zoomed-view)))

(test "displaying the buffer again while it is zoomed keeps what q brings back"
  (start!)
  (show-zoomed)
  (check (eq? notes (show-zoomed)))
  (quit!)
  (check-equal? #f (layout:zoomed-view))
  (check-equal? '("*explorer*" "notes.org" "*pi*") (names)))

(test "q on another buffer of a view the display made keeps the display's record, so a later q deletes the view and the zoom before comes back"
  (start!)
  (layout:zoom #f)
  (layout:select! explorer)
  (let ([v (show-zoomed)])
    (layout:select! v)
    (layout:switch-to-buffer (named "other"))
    (quit!)
    (check-equal? "*status*" (name-of v))
    (check (eq? v (layout:zoomed-view)))
    (quit!)
    (check (not (memq v (layout:views))))
    (check (eq? notes (layout:zoomed-view)))
    (check-equal? '("*explorer*" "notes.org") (names))
    (layout:zoom #f)))

(test "under inhibit-same-view? the buffer goes to another view, zoomed, which is selected since the zoom hides the selected one"
  (start!)
  (let ([v (parameterize ([layout:inhibit-same-view? #t]) (layout:display-zoomed (status)))])
    (check (eq? pi v))
    (check-equal? "notes.org" (name-of notes))
    (check (eq? pi (layout:zoomed-view)))
    (check (eq? pi (layout:selected-view)))))

(test "as a display rule's action it zooms what layout:display-buffer shows"
  (start!)
  (let ([status? (lambda (b) (string=? (buffers:name b) "*status*"))])
    (tables:set! layout:display-rules status? layout:display-zoomed)
    (check (eq? notes (layout:display-buffer (status))))
    (check (eq? notes (layout:zoomed-view)))
    (quit!)
    (check-equal? #f (layout:zoomed-view))
    (tables:remove! layout:display-rules status?)))

(test "display-zoomed takes a buffer"
  (check-raises (test-runner:raised-with 'layout:display-zoomed "not a buffer") (layout:display-zoomed 'status)))

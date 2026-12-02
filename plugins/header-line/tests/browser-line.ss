(import (ui) (tuna) (test) (test-runner) (test-user) (test-browser) (cdp page) (haml) (layout) (views) (buffers) (document)
        (keys) (commands) (options) (tables) (header-line))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (box e) (test-browser:call (lambda () (element-box e))))

(define long-line (string-append "pid  " (make-string 400 #\x) "\n"))

(define listing
  (buffers:make (buffers:free-name "listing")
    (apply string-append long-line (map (lambda (i) (format "~4a x\n" (+ i 1))) (iota 200)))))

(buffers:with-buffer listing (options:set-local! views:wrap-lines #f))

(define clicked #f)

(commands:define-command (note-header-click [event (keys:command-event)])
  "Notes the part a click on the header line named and the view it belongs to."
  (let ([posn (keys:event-start event)])
    (set! clicked (list (views:posn-part posn) (layout:part-view (views:posn-node posn))))))

(tables:define-table name-keys "Clicks on a column name.")

(keys:bind! name-keys "<mouse-1>" note-header-click)
(keys:bind! name-keys "<down-mouse-1>" keys:ignore)

(define (show-columns v)
  (and (eq? (views:buffer v) listing)
       (haml (:span ([data-keymap (views:keymap-mark name-keys)] [data-part "pid"]) "PID") "  Args")))

(ui:define-segment columns (show show-columns))

(tables:set! header-line:segments columns 10)

(layout:switch-to-buffer listing)

(define v (layout:selected-view))

(test-browser:wait-for-applied page)

(define (view-element) (car (query (format "#view-~a" (views:id v)))))

(define (line-element) (car (query (format ".layout-view:has(> #view-~a) > .header-line" (views:id v)))))

(define (name-element) (car (query (format ".layout-view:has(> #view-~a) > .header-line [data-part]" (views:id v)))))

(define (first-row-x)
  (let ([line (car (query (format "#view-~a .line[data-line=\"1\"]" (views:id v))))])
    (rectangle-x (box line))))

(test "the line is drawn above the view and stays put while the view scrolls down"
  (let ([before (rectangle-y (box (line-element)))])
    (check (< before (rectangle-y (box (view-element)))))
    (views:scroll-to! v (document:line-start (buffers:document listing) 150) (views:align top))
    (test-browser:wait-for-applied page)
    (check-equal? before (rectangle-y (box (line-element))))))

(test "the line's first name stands over the rows' first characters"
  (views:scroll-to! v 1 (views:align top))
  (test-browser:wait-for-applied page)
  (check (< (abs (- (rectangle-x (box (name-element))) (first-row-x))) 0.5)))

(test "with a gutter of 3 em the name still stands over the rows' first characters"
  (let ([numbers (lambda (view c start end) (and (eq? view v) (list (list 1 "1"))))])
    (tables:set! views:gutter-sources numbers (views:gutter-column 1 "numbers" 3))
    (test-browser:wait-for-applied page)
    (check (< (abs (- (rectangle-x (box (name-element))) (first-row-x))) 0.5))
    (tables:remove! views:gutter-sources numbers)
    (test-browser:wait-for-applied page)))

(test "the line moves sideways with the view, and back"
  (let ([before (rectangle-x (box (name-element)))] [view (box (view-element))])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x view) 200) (+ (rectangle-y view) 40)) 300 0)))
    (test-runner:wait-until (lambda () (< (rectangle-x (box (name-element))) (- before 100))))
    (check (< (abs (- (rectangle-x (box (name-element))) (first-row-x))) 0.5))
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x view) 200) (+ (rectangle-y view) 40)) -3000 0)))
    (test-runner:wait-until (lambda () (< (abs (- (rectangle-x (box (name-element))) before)) 0.5)))))

(test "a click on a name names its part and the view whose line it is, and leaves point"
  (let ([point (views:point v)])
    (test-browser:click! page (name-element))
    (check-equal? (list "pid" v) clicked)
    (check-equal? point (views:point v))))

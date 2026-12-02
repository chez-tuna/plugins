(import (ui) (tuna) (test) (test-runner) (test-user) (web) (layout) (layout-split) (views) (buffers) (document) (keys)
        (commands) (modes) (options) (tables) (haml) (header-line))

(define (view) (layout:selected-view))

(define notes (buffers:make "notes" "one\ntwo\n"))
(define other (buffers:make "other" "three\n"))

(views:set-buffer! (view) notes)

(define (window-element client window)
  (let ([at (number->string (document:node-start (layout:view-node window)))])
    (find (lambda (e) (equal? at (test-user:element-attribute e "data-at")))
          (test-user:elements (test-user:screen client) "layout-view"))))

(define (line-of window)
  (test-user:settle)
  (let ([lines (test-user:elements (window-element (test-user:client) window) "header-line")])
    (and (pair? lines) (car lines))))

(define (segments-of window)
  (let ([line (line-of window)])
    (and line
         (map (lambda (e) (cons (test-user:element-attribute e "data-segment") (test-user:element-text e)))
              (test-user:elements line "header-line-segment")))))

(define (in-notes text)
  (lambda (v) (and (eq? (views:buffer v) notes) text)))

(ui:define-segment columns (show (in-notes "Name  Size")))
(ui:define-segment crumbs (show (in-notes "notes > top")))

(define columns-name (symbol->string columns))
(define crumbs-name (symbol->string crumbs))

(test "defining a segment shows nothing until it is placed in header-line:segments"
  (check-equal? #f (line-of (view))))

(test "a placed segment that shows draws a line above the view inside the view atom's element, before the view"
  (tables:set! header-line:segments columns 10)
  (check-equal? (list (cons columns-name "Name  Size")) (segments-of (view)))
  (let* ([e (window-element (test-user:client) (view))]
         [classes (map (lambda (child) (test-user:element-attribute child "class")) (filter pair? (cddr e)))])
    (check-equal? "header-line" (car classes))
    (check (member "view" classes))))

(test "two placed segments draw in order of their numbers; removing one's key leaves the other"
  (tables:set! header-line:segments crumbs 5)
  (check-equal? (list crumbs-name columns-name) (map car (segments-of (view))))
  (tables:set! header-line:segments crumbs 20)
  (check-equal? (list columns-name crumbs-name) (map car (segments-of (view))))
  (tables:remove! header-line:segments crumbs)
  (check-equal? (list columns-name) (map car (segments-of (view)))))

(test "a view where every placed segment shows #f has no line; every view of a buffer where one shows has one"
  (views:set-buffer! (view) other)
  (check-equal? #f (line-of (view)))
  (views:set-buffer! (view) notes)
  (layout-split:split-view! (view) (layout-split:direction row))
  (check-equal? '(#t #t) (map (lambda (w) (and (line-of w) #t)) (layout:views)))
  (layout:reset-layout))

(ui:define-segment everywhere (show (lambda (v) "all")))

(test "a locked part has no line"
  (tables:set! header-line:segments everywhere 30)
  (let ([bar ((layout-split:display-at-side (layout:direction down) 50 'content '((locked . #t))) (buffers:make "*bar*" ""))])
    (check (layout:locked? (layout:view-node bar)))
    (check-equal? #f (line-of bar))
    (check (line-of (view)))
    (layout:delete-part! (layout:region-of bar)))
  (tables:remove! header-line:segments everywhere))

(test "the line carries the gutter views drew for the client, and the view's text scale as a factor"
  (let ([line (line-of (view))])
    (check-equal? "--header-line-gutter: 0em" (test-user:element-attribute line "style"))
    (check-equal? #f (test-user:element-attribute line "data-text-scale")))
  (let ([numbers (lambda (v c start end) (and (eq? (views:buffer v) notes) (list (list 1 "1"))))])
    (tables:set! views:gutter-sources numbers (views:gutter-column 1 "numbers" 3))
    (views:set-option! (view) views:text-scale 1)
    (let ([line (line-of (view))])
      (check-equal? "--header-line-gutter: 3em; --header-line-text-scale: 1.2" (test-user:element-attribute line "style"))
      (check-equal? "" (test-user:element-attribute line "data-text-scale")))
    (views:set-option! (view) views:text-scale 0)
    (tables:remove! views:gutter-sources numbers)))

(define clicked '())

(commands:define-command (note-click [event (keys:command-event)])
  "Notes the view whose header line was clicked and the part the click named."
  (let ([posn (keys:event-start event)])
    (set! clicked (list (eq? (views:current) layout:screen-view)
                        (layout:part-view (views:posn-node posn))
                        (views:posn-part posn)))))

(tables:define-table name-keys "Clicks on a name in the header line.")

(keys:bind! name-keys "<mouse-1>" note-click)
(keys:bind! name-keys "<down-mouse-1>" keys:ignore)

(define (show-names v)
  (and (eq? (views:buffer v) notes)
       (haml (:span ([data-keymap (views:keymap-mark name-keys)] [data-part "size"]) "Size"))))

(ui:define-segment names (show show-names))

(test "a click on a marked element of the line runs its keymap's command in layout:screen-view, which finds the view and the part"
  (tables:remove! header-line:segments columns)
  (tables:set! header-line:segments names 10)
  (let ([name (car (test-user:elements-with (line-of (view)) "data-part"))])
    (test-user:click-element! name)
    (check-equal? (list #t (view) "size") clicked)))

(ui:define-segment broken (show (lambda (v) (error 'broken "no header here"))))
(ui:define-segment wrong (show (lambda (v) 42)))

(test "a show procedure that raises, or returns what is not HTML, a string or #f, is reported once for its view and shows nothing"
  (tables:set! header-line:segments broken 1)
  (tables:set! header-line:segments wrong 2)
  (check-equal? '("no header here" "a show procedure returned what is not HTML, a string or #f")
    (map condition-message (test-runner:reports-during (lambda () (line-of (view)) (line-of (view))))))
  (check-equal? (list (symbol->string names)) (map car (segments-of (view))))
  (tables:remove! header-line:segments broken)
  (tables:remove! header-line:segments wrong))

(test "a place that is not a real number is reported once and its segment not shown"
  (tables:set! header-line:segments columns 'first)
  (check-equal? '("not a place") (map condition-message (test-runner:reports-during (lambda () (line-of (view)) (line-of (view))))))
  (check-equal? (list (symbol->string names)) (map car (segments-of (view))))
  (tables:remove! header-line:segments columns))

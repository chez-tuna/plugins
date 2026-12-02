(import (tuna) (test) (test-runner) (haml) (views) (buffers) (document) (options) (tables) (keys) (commands) (test-user)
        (views-test page) (views-test text))

(define desktop (views-test/page:open 400))
(define phone (views-test/page:open 200))

(define (client page) (views-test/page:client page))

(define (drawn page view) (views-test/page:view-element page view))

(define clicked '())

(commands:define-command (note-click)
  "Notes where the mark clicked stands."
  (let ([posn (keys:event-start (keys:command-event))])
    (set! clicked (cons (views:posn-point posn) clicked))))

(commands:define-command (note-mark-click)
  "Notes that a mark was clicked, and where it stands."
  (let ([posn (keys:event-start (keys:command-event))])
    (set! clicked (cons (list 'mark (views:posn-point posn)) clicked))))

(tables:define-table mark-keys "The keys of a test's marks.")

(keys:bind! mark-keys "<mouse-1>" note-mark-click)

(define (draw-mark node view)
  (haml (:span.test-mark ([data-keymap (views:keymap-mark mark-keys)]) "+")))

(buffers:define-kind mark (content atom) (draw draw-mark))

(define b (buffers:make (buffers:free-name "marked") "alpha\nbeta\n\ngamma\n"))
(define v (views:make b))

(define (line-start line) (views-test/text:line-start v line))

;; Where a line's first item starts: the first line's start is its
;; node's opening, before its first character.
(define (item-start line) (if (= line 1) (+ (line-start 1) 1) (line-start line)))

(tables:define-table text-keys "The keys of a test's text.")

(keys:bind! text-keys "<mouse-1>" note-click)

(buffers:define-layer clicks (keymap text-keys))

(buffers:add-span! (buffers:layer b clicks) 0 (document:length (buffers:document b)) '())

;; The changes column marks lines 1 and 3; the authors column every
;; line but the empty one, and is drawn for the desktop only.
(define (changes view c start end)
  (and (eq? view v) (list (list (line-start 1) (mark '())) (list (line-start 3) (mark '())))))

(define (authors view c start end)
  (and (eq? view v) (eq? c (client desktop))
       (list (list (line-start 1) "Ada") (list (line-start 2) "Bob") (list (line-start 4) "Ada"))))

(define (cells-of line)
  (map (lambda (cell) (list (test-user:element-attribute cell "data-gutter") (test-user:element-text cell)))
       (test-user:elements line "view-gutter-cell")))

(define (lines-of e) (filter (lambda (l) (test-user:element-attribute l "data-line")) (test-user:elements e "line")))

(define (gutter-size e)
  (let ([style (test-user:element-attribute e "style")])
    (and style (let loop ([i 0])
                 (cond
                   [(> (+ i 20) (string-length style)) #f]
                   [(string=? "--views-gutter-size:" (substring style i (+ i 20))) (substring style (+ i 21) (string-length style))]
                   [else (loop (+ i 1))])))))

(test "each line starting in the drawn run holds one cell per drawn column, in column order, empty where its source has no entry"
  (tables:set! views:gutter-sources authors (views:gutter-column 20 "authors" 4))
  (tables:set! views:gutter-sources changes (views:gutter-column 10 "changes" 0.5))
  (let ([e (drawn desktop v)])
    (check-equal? '((("changes" "+") ("authors" "Ada")) (("changes" "") ("authors" "Bob")) (("changes" "+") ("authors" ""))
                    (("changes" "") ("authors" "Ada")) (("changes" "") ("authors" "")))
                  (map cells-of (lines-of e)))
    (check-equal? "4.5em" (gutter-size e))))

(test "a source returning #f for a client draws no column for it, and its padding is not added"
  (let ([e (drawn phone v)])
    (check-equal? '((("changes" "+")) (("changes" "")) (("changes" "+")) (("changes" "")) (("changes" "")))
                  (map cells-of (lines-of e)))
    (check-equal? "0.5em" (gutter-size e))))

(test "views:gutter-size gives each client the width drawn for it, and raises for what is not a view or a client"
  (drawn desktop v)
  (drawn phone v)
  (check-equal? '(4.5 0.5) (map (lambda (page) (views:gutter-size v (client page))) (list desktop phone)))
  (check-equal? 0 (views:gutter-size (views:make b) (client desktop)))
  (check-raises assertion-violation? (views:gutter-size 'v (client desktop)))
  (check-raises assertion-violation? (views:gutter-size v 'desktop)))

(test "a cell stands for where its line's first item starts: data-at and data-to both that place; each cell is its column's width"
  (let ([cells (test-user:elements (drawn desktop v) "view-gutter-cell")])
    (check-equal? (list (line-start 2) (line-start 2))
                  (map (lambda (a) (string->number (test-user:element-attribute (caddr cells) a))) '("data-at" "data-to")))
    (check-equal? '("--views-gutter-cell-size: 0.5em" "--views-gutter-cell-size: 4em")
                  (map (lambda (c) (test-user:element-attribute c "style")) (list (car cells) (cadr cells))))))

(test "a click on a mark runs the keymap marked on it, at the line's start; a click on a cell's text is a click at the line's start"
  (set! clicked '())
  (views:set-point! v (line-start 4))
  (test-user:click-element! (client desktop) (car (test-user:elements (drawn desktop v) "test-mark")) "<mouse-1>")
  (check-equal? (list (list 'mark (item-start 1))) clicked)
  (let ([bob (find (lambda (c) (equal? "Bob" (test-user:element-text c))) (test-user:elements (drawn desktop v) "view-gutter-cell"))])
    (test-user:click-element! (client desktop) bob "<mouse-1>")
    (check-equal? (list (item-start 2) (list 'mark (item-start 1))) clicked)))

(test "with no source answering, a view draws no gutter and no gutter size"
  (tables:remove! views:gutter-sources authors)
  (tables:remove! views:gutter-sources changes)
  (let ([e (drawn desktop v)])
    (check-equal? '() (test-user:elements e "view-gutter"))
    (check-equal? #f (gutter-size e))
    (check-equal? 0 (views:gutter-size v (client desktop)))))

(define (classes-in e)
  (let walk ([e e] [acc '()])
    (if (and (pair? e) (symbol? (car e)) (not (eq? (car e) '@)))
        (let ([acc (let ([c (test-user:element-attribute e "class")]) (if c (cons c acc) acc))])
          (fold-left (lambda (acc child) (walk child acc)) acc (cdr e)))
        acc)))

(test "the cells follow a datum drawn before the line's text, and stand outside the region where it covers the line's start"
  (buffers:define-layer headings (priority 0))
  (buffers:add-span! (buffers:layer b headings) (line-start 2) (line-start 2) '((before . "Heading")))
  (tables:set! views:gutter-sources changes (views:gutter-column 10 "changes" 0.5))
  (views:set-mark! v (line-start 1))
  (views:set-point! v (line-start 3))
  (let ([line (cadr (lines-of (drawn desktop v)))])
    (check-equal? '("datum" "view-gutter")
                  (filter (lambda (c) (member c '("datum" "view-gutter"))) (reverse (classes-in line))))
    (check (pair? (test-user:elements line "region")))
    (check-equal? '() (filter (lambda (r) (pair? (test-user:elements r "view-gutter"))) (test-user:elements line "region"))))
  (views:set-mark! v #f)
  (buffers:remove-span! (buffers:layer b headings) '((before . "Heading"))))

(test "a line longer than a segment, wrapped, carries its cells on its first segment only"
  (let* ([long (buffers:make (buffers:free-name "long") (string-append (make-string 1500 #\x) "\nshort\n"))]
         [lv (views:make long)]
         [every-line (lambda (view c start end)
                       (and (eq? view lv) (list (list 1 "1") (list (views-test/text:line-start lv 2) "2"))))])
    (tables:set! views:gutter-sources every-line (views:gutter-column 30 "numbers" 2))
    (let* ([e (drawn desktop lv)] [items (lines-of e)])
      (check (> (length (filter (lambda (l) (test-user:element-attribute l "data-segment")) items)) 1))
      (check-equal? '("0") (filter values (map (lambda (l) (test-user:element-attribute l "data-segment"))
                                               (filter (lambda (l) (pair? (test-user:elements l "view-gutter"))) items))))
      (check-equal? '((("numbers" "1")) (("numbers" "2")))
                    (list-head (map cells-of (filter (lambda (l) (pair? (test-user:elements l "view-gutter"))) items)) 2)))
    (tables:remove! views:gutter-sources every-line)))

(test "a source that raises, or returns what is not a list of entries, is reported, and the view draws without its column"
  (let ([broken (lambda (view c start end) (error 'broken "no cells here"))]
        [malformed (lambda (view c start end) '((1)))]
        [e #f])
    (tables:set! views:gutter-sources broken (views:gutter-column 1 "broken" 1))
    (check-equal? '("no cells here") (map condition-message (test-runner:reports-during (lambda () (set! e (drawn desktop v))))))
    (check-equal? '((("changes" "+")) (("changes" "")) (("changes" "+")) (("changes" ""))) (list-head (map cells-of (lines-of e)) 4))
    (tables:remove! views:gutter-sources broken)
    (tables:set! views:gutter-sources malformed (views:gutter-column 1 "malformed" 1))
    (check-equal? '("a source returned what is not a list of entries")
                  (map condition-message (test-runner:reports-during (lambda () (set! e (drawn desktop v))))))
    (tables:remove! views:gutter-sources malformed)))

(test "views:gutter-column checks its order, its name and its width"
  (check-raises assertion-violation? (views:gutter-column 'first "a" 1))
  (check-raises assertion-violation? (views:gutter-column 1 "Not a name" 1))
  (check-raises assertion-violation? (views:gutter-column 1 "a" 0))
  (check (views:gutter-column? (views:gutter-column 1.5 "line-numbers" 3))))

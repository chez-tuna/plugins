(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (views) (layout) (buffers) (document) (options) (tables) (web)
        (editing) (views-test md) (views-test text))

;; As a listing draws its columns, an entry's text starts well right of
;; the view's left edge.
(define (draw-entry node view)
  (haml (:div ([style "display: flex; white-space: pre"]) (:span "drwxr-xr-x 2 owner 4096 Nov 28 01:34 ")
          (views:draw-children view node))))

(buffers:define-kind entry (draw draw-entry))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(define long-name (string-append (make-string 300 #\z) "-fox-" (make-string 20 #\z)))

(define b
  (buffers:make (buffers:free-name "sideways")
    (views-test/md:doc '()
      (views-test/md:para '() (views-test/md:link '() "aaaaaaaaaa") "/" (views-test/md:link '() "klmnopqrst") "/\n")
      (entry '() "short-fox\n")
      (entry '() (string-append long-name "\n"))
      (views-test/md:para '() (make-string 200 #\x) "\n"))))

(buffers:with-buffer b (options:set-local! views:wrap-lines #f))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(test-browser:wait-for-applied page)

(define (column) (let-values ([(column line) (views:hscroll v (test-browser:client page))]) column))

(define (shown? p)
  (exists (lambda (r) (and (<= (car r) p) (< p (cdr r)))) (views:shown-ranges v (test-browser:client page))))

(define (position-of text) (views-test/text:position-of v text))

(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))

(define (link-char-width)
  (let ([link (box (format "#view-~a .md-link" (views:id v)))])
    (/ (rectangle-width link) 10)))

(define scroll-report (tables:ref web:input-handlers "scroll"))

;; A hand's scroll is reported once it comes to rest, with the column,
;; and only then becomes the view's place, which a buffer the view
;; leaves keeps; so the wait is for that report, not the first that
;; moves the column.
(define (wheel! dx)
  (let ([before (column)] [view (box (format "#view-~a" (views:id v)))] [settled? #f])
    (tables:set! web:input-handlers "scroll"
      (lambda (c item)
        (when (eq? #t (cdr (assoc "settled" item))) (set! settled? #t))
        (scroll-report c item)))
    (test-browser:call
      (lambda ()
        (page-wheel! page (make-point (+ (rectangle-x view) (/ (rectangle-width view) 2)) (+ (rectangle-y view) 40)) dx 0)))
    (test-runner:wait-until (lambda () (and settled? (not (= before (column))))))
    (tables:set! web:input-handlers "scroll" scroll-report)
    (test-browser:wait-for-applied page)))

(test "where lines do not wrap, the column at the left edge is 0 before any sideways scroll, though the first line is links"
  (check-equal? 0 (column)))

(test "scrolled sideways into a line of links, the column at the left edge is counted inside the link it cuts"
  (wheel! (+ (* 5 (link-char-width)) 1))
  (check-equal? 6 (column))
  (wheel! -2000)
  (check-equal? 0 (column)))

(test "shown-ranges holds what each line shows between the edges, wherever a line's text starts"
  (let ([short (position-of "short-fox")] [far (+ (position-of long-name) 301)] [x (position-of "xxxx")])
    (check (shown? short))
    (check (shown? (position-of "aaaaaaaaaa")))
    (check (not (shown? far)))
    (check (shown? x))
    (wheel! 100000)
    (check (not (shown? short)))
    (check (not (shown? (position-of "klmnopqrst"))))
    (check (shown? far))
    (check (not (shown? x)))
    (wheel! -100000)))

;; A line longer than a segment is drawn in segments near the view's
;; columns and a gap for the rest, which the page does not draw.
(test "shown-ranges leaves out the undrawn rest of a line longer than a segment until the view reaches it"
  (let* ([long (buffers:make (buffers:free-name "long") (string-append (make-string 1200 #\x) " fox\nnext\n"))]
         [fox (+ (document:line-start (buffers:document long) 1) 1201)])
    (buffers:with-buffer long (options:set-local! views:wrap-lines #f))
    (layout:switch-to-buffer long)
    (test-browser:wait-for-applied page)
    (check (shown? 1))
    (check (not (shown? fox)))
    ;; Text changed since the page's report, so views asks the page,
    ;; which by now draws the line's rest as a gap.
    (buffers:insert! long (document:line-start (buffers:document long) 2) "z")
    (check (not (shown? fox)))
    (test-browser:press! page "C-e")
    (test-runner:wait-until (lambda () (> (column) 0)))
    (test-browser:wait-for-applied page)
    (check (shown? fox))
    (check (not (shown? 1)))
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)
    (check-equal? 0 (column))))

(define scroll-reports '())

(define (scroll-report-count c item)
  (set! scroll-reports (cons item scroll-reports))
  (scroll-report c item))

;; Each report draws its client again, so a fling that reported each
;; step it took would draw at the speed of a round trip.
(test "a hand's sideways scroll reports where it went once it comes to rest, not at each step"
  (let ([view (box (format "#view-~a" (views:id v)))] [before (column)])
    (tables:set! web:input-handlers "scroll" scroll-report-count)
    (set! scroll-reports '())
    (test-browser:call
      (lambda ()
        (cdp-call (page-session page) "Input.synthesizeScrollGesture"
          `(("x" . ,(inexact (+ (rectangle-x view) (/ (rectangle-width view) 2)))) ("y" . ,(inexact (+ (rectangle-y view) 40)))
            ("xDistance" . -600.0) ("yDistance" . 0.0) ("speed" . 800) ("gestureSourceType" . "mouse")))))
    (test-runner:wait-until (lambda () (exists (lambda (r) (eq? #t (cdr (assoc "settled" r)))) scroll-reports)))
    (test-browser:wait-for-applied page)
    (check (> (column) before))
    (check (<= (length (filter (lambda (r) (and (eq? #t (cdr (assoc "hand" r))) (eq? #f (cdr (assoc "settled" r)))))
                               scroll-reports))
               1))
    (tables:set! web:input-handlers "scroll" scroll-report)
    (wheel! -2000)))

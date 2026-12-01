(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp page) (design-tokens) (faces) (layout) (layout-split) (views)
        (buffers) (document) (editing) (status-line))

(define page (test-browser:open (page-options [width 1200] [height 600] [color-scheme (color-scheme light)])))

(define (query p selector) (test-browser:call (lambda () (page-query p selector))))

(define (style e property) (test-browser:call (lambda () (element-style e property))))

(define (box e) (test-browser:call (lambda () (element-box e))))

(define (status-line-of p v) (car (query p (format ".layout-view:has(> #view-~a) > .status-line" (views:id v)))))

(define (unlocked-views) (filter (lambda (v) (not (layout:locked? (layout:view-node v)))) (layout:views)))

(test-user:show! "one\ntwo\nthree|\n")

(define notes (layout:selected-view))

(test "the selected view's status line has the focus edge and the active background, the others neither, and the look follows the selection"
  (test-user:press! "C-x 3")
  (test-browser:wait-for-applied page)
  (let ([other (car (remq notes (unlocked-views)))])
    (define (look v) (let ([e (status-line-of page v)]) (list (style e "box-shadow") (style e "background-color"))))
    (let ([selected (look notes)] [unselected (look other)])
      (check-equal? "none" (car unselected))
      (check (not (equal? "none" (car selected))))
      (check (not (equal? (cadr selected) (cadr unselected))))
      (layout:select! other)
      (test-browser:wait-for-applied page)
      (check-equal? (list selected unselected) (list (look other) (look notes)))))
  (layout:select! notes)
  (test-user:press! "C-x 1"))

(test "in a narrow view the region's size gives way first while the name, the position and the major mode stay whole; narrower still, the name is cut short with an ellipsis"
  (views:set-mark! notes 1)
  (test-browser:wait-for-applied page)
  (let ([names '("status-line:buffer-name" "status-line:position" "status-line:percent-position" "status-line:major-mode")])
    (define (segment p name) (car (query p (format "#view-~a ~~ .status-line [data-segment=\"~a\"]" (views:id notes) name))))
    (define (widths p) (map (lambda (name) (rectangle-width (box (segment p name)))) (cons "status-line:region-size" names)))
    (define (widths-at width)
      (let* ([p (test-browser:open (page-options [width width] [height 600] [color-scheme (color-scheme light)]))] [found (widths p)])
        (test-browser:close! p)
        found))
    (let ([whole (widths page)] [narrow (widths-at 300)] [narrower (widths-at 150)])
      (check-equal? (cdr whole) (cdr narrow))
      (check (< 0 (car narrow) (car whole)))
      (check (zero? (car narrower)))
      (check (< (cadr narrower) (cadr whole)))
      (check-equal? "ellipsis" (style (segment page "status-line:buffer-name") "text-overflow"))))
  (views:set-mark! notes #f))

(define long (buffers:make (buffers:free-name "long") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 300)))))

(define (top-line client) (document:line (buffers:document long) (views:top notes client)))

;; A wheel that scrolls nothing gives nothing to wait for, so a wheel over
;; the view follows it, and how far the view went shows the first moved
;; nothing.
(test "the wheel over a status line scrolls nothing"
  (layout:switch-to-buffer long)
  (views:set-point! notes 1)
  (test-browser:wait-for-applied page)
  (let ([client (test-browser:client page)] [line (box (status-line-of page notes))]
        [text (box (car (query page (format "#view-~a" (views:id notes)))))])
    (check-equal? 1 (top-line client))
    (test-browser:call
      (lambda ()
        (page-wheel! page (make-point (+ (rectangle-x line) 100) (+ (rectangle-y line) (/ (rectangle-height line) 2))) 0 2000)
        (page-wheel! page (make-point (+ (rectangle-x text) 100) (+ (rectangle-y text) 40)) 0 40)))
    (test-runner:wait-until (lambda () (not (eqv? 1 (top-line client)))))
    (check (< (top-line client) 10))))

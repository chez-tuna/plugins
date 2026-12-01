(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (document) (replace) (echo-area) (status-line) (minibuffer))

(define page (test-browser:open (page-options [width 1200] [height 600] [color-scheme (color-scheme light)])))

(define b (buffers:make (buffers:free-name "long") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 300)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (px text) (string->number (substring text 0 (- (string-length text) 2))))

(define (rows-around-point)
  (test-browser:call
    (lambda ()
      (let* ([view (car (page-query page (format "#view-~a" (views:id v))))]
             [cursor (car (page-query page (format "#view-~a .primary" (views:id v))))]
             [line (px (element-style view "--views-line-height"))]
             [box (element-box view)]
             [top (+ (rectangle-y box) (px (element-style view "padding-top")))]
             [bottom (- (+ (rectangle-y box) (rectangle-height box)) (px (element-style view "padding-bottom")))]
             [c (element-box cursor)])
        (list (exact (round (/ (- (rectangle-y c) top) line)))
              (exact (round (/ (- bottom (+ (rectangle-y c) (rectangle-height c))) line))))))))

(define (put-foo! line)
  (let* ([doc (buffers:document b)] [start (document:line-start doc line)])
    (buffers:replace! b start (+ start 4) "foo ")))

(views:set-point! v 1)
(test-browser:wait-for-applied page)

(define rows (+ 1 (cadr (rows-around-point))))

(put-foo! (+ rows (quotient rows 2)))
(put-foo! (* 4 rows))

(test "M-% asks about a match within the view's height below it on the bottom row, and about a farther one centred"
  (test-browser:press! page "M-%")
  (test-browser:type! page "foo")
  (test-browser:press! page "RET")
  (test-browser:type! page "bar")
  (test-browser:press! page "RET")
  (test-browser:wait-for-applied page)
  (check-equal? 0 (cadr (rows-around-point)))
  (test-browser:press! page "n")
  (test-browser:wait-for-applied page)
  (let ([around (rows-around-point)])
    (check (<= (abs (- (car around) (cadr around))) 1)))
  (test-browser:press! page "q"))

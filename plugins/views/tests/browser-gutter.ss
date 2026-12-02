(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (design-tokens) (views) (layout) (buffers) (document)
        (options) (tables) (keys) (commands) (editing) (views-test text))

(define page (test-browser:open (page-options [width 800] [height 600] [color-scheme (color-scheme light)])))

(define long-text (string-append (make-string 1500 #\x) " end"))

(define (text-of extra-line)
  (string-append "alpha beta\n" "short\n" extra-line "\n" "after\n" (views-test/text:lines 60)))

(define b (buffers:make (buffers:free-name "gutter") (text-of long-text)))

(define (line-start view line) (views-test/text:line-start view line))

(buffers:define-layer headings (priority 0))

(buffers:define-layer words (priority 1))

;; A change mark on every line, and a margin naming an author, wider
;; than its column, on lines 1 to 4.
(define (marks view c start end)
  (and (eq? (views:buffer view) b)
       (let ([doc (buffers:document b)])
         (let loop ([line (document:line doc start)] [acc '()])
           (if (or (> line (document:line doc end)) (> line (document:line doc (document:length doc))))
               (reverse acc)
               (loop (+ line 1) (cons (list (document:line-start doc line) "|") acc)))))))

(define (margin view c start end)
  (and (eq? (views:buffer view) b)
       (map (lambda (line) (list (line-start view line) "Ada Lovelace, the first programmer"))
            (filter (lambda (line) (<= line (document:line (buffers:document b) (document:length (buffers:document b))))) '(1 2 3 4)))))

(tables:set! views:gutter-sources marks (views:gutter-column 10 "marks" 0.5))
(tables:set! views:gutter-sources margin (views:gutter-column 20 "margin" 4))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(test-browser:wait-for-applied page)

(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))

(define (boxes selector) (test-browser:call (lambda () (map element-box (page-query page selector)))))

(define (style selector property) (test-browser:call (lambda () (element-style (car (page-query page selector)) property))))

(define (view-selector) (format "#view-~a" (views:id v)))

(define (line-selector line) (format "~a .line[data-line=\"~a\"]" (view-selector) line))

(define (cell-selector line column) (format "~a .view-gutter-cell[data-gutter=\"~a\"]" (line-selector line) column))

(define (js expression)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" expression) (cons "returnByValue" #t)))))])
    (cond
      [(assoc "exceptionDetails" answer) => (lambda (e) (error 'js "the page raised" expression (cdr e)))]
      [else (cdr (assoc "value" (cdr (assoc "result" answer))))])))

(define (view-js expression) (js (format "(() => { const view = document.querySelector('~a'); return ~a; })()" (view-selector) expression)))

(define (right r) (+ (rectangle-x r) (rectangle-width r)))

(define (near? a b) (< (abs (- a b)) 1.5))

(define (padding-start) (view-js "parseFloat(getComputedStyle(view).paddingInlineStart)"))

(define (padding-end) (view-js "parseFloat(getComputedStyle(view).paddingInlineEnd)"))

;; Where the view's padding starts, on the screen: its border box's left.
(define (view-left) (view-js "view.getBoundingClientRect().left + view.clientLeft"))

(define (text-left) (+ (view-left) (padding-start) (- (view-js "view.scrollLeft"))))

;; The x where the line's text starts, from a range after its gutter.
(define (line-text-left line)
  (js (format "(() => { const line = document.querySelector('~a'); const g = line.querySelector('.view-gutter'); const r = document.createRange(); r.setStartAfter(g); r.setEnd(line, line.childNodes.length); return r.getClientRects()[0].left; })()"
              (line-selector line))))

(define (settle!) (test-browser:wait-for-applied page))

;; The middle of the line's first character lies within the cell's rows.
(define (beside-first-row? cell line)
  (let ([middle (js (format "(() => { const r = document.createRange(); const t = document.evaluate('.//text()[not(ancestor::*[contains(@class, \"view-gutter\")])]', document.querySelector('~a'), null, XPathResult.FIRST_ORDERED_NODE_TYPE, null).singleNodeValue; r.setStart(t, 0); r.setEnd(t, 1); const b = r.getBoundingClientRect(); return b.top + b.height / 2; })()"
                            (line-selector line)))])
    (<= (rectangle-y cell) middle (+ (rectangle-y cell) (rectangle-height cell)))))

(test "the gutter widens the view's padding by its columns, the cells stand in it beside their line, and the text starts after it"
  (let ([cell (box (cell-selector 2 "marks"))] [m (box (cell-selector 2 "margin"))] [em (view-js "parseFloat(getComputedStyle(view).fontSize)")])
    (check (near? (- (padding-start) (* 4.5 em)) (padding-end)))
    (check (near? (rectangle-width cell) (* 0.5 em)))
    (check (near? (rectangle-width m) (* 4 em)))
    (check (near? (rectangle-x m) (right cell)))
    (check (near? (right m) (line-text-left 2)))
    (check (near? (right m) (text-left)))
    (check (near? (rectangle-y cell) (rectangle-y (box (line-selector 2)))))
    (check (near? (rectangle-height cell) (view-js "parseFloat(getComputedStyle(view).lineHeight)")))))

(test "a margin wider than its column is cut to one row"
  (check (near? (rectangle-height (box (cell-selector 1 "margin"))) (rectangle-height (box (cell-selector 1 "marks"))))))

(test "a wrapped line longer than a segment carries one set of cells, beside its first row"
  (let ([cells (boxes (format "~a .view-gutter-cell[data-gutter=\"marks\"]" (line-selector 3)))])
    (check-equal? 1 (length cells))
    (check (beside-first-row? (car cells) 3))))

(test "a datum drawn above a line leaves the line's cells beside its first text row, below the datum"
  (buffers:add-span! (buffers:layer b headings) (line-start v 2) (line-start v 2) '((before . "A heading\n")))
  (settle!)
  (let ([heading-bottom (js (format "(() => { const r = document.createRange(); r.selectNodeContents(document.querySelector('~a .datum')); return r.getBoundingClientRect().bottom; })()" (line-selector 2)))]
        [cell (box (cell-selector 2 "marks"))])
    (check (>= (rectangle-y cell) (- heading-bottom 1.5))))
  (buffers:remove-span! (buffers:layer b headings) '((before . "A heading\n")))
  (settle!))

(test "a click on a cell's text, or on its mark, is a click at its line's start; a click on the text is the text's"
  (test-browser:click! page (test-browser:call (lambda () (car (page-query page (cell-selector 2 "margin"))))))
  (check-equal? (line-start v 2) (views:point v))
  (buffers:add-span! (buffers:layer b words) 7 11 '((face . keyword)))
  (settle!)
  (test-browser:click! page (test-browser:call (lambda () (car (page-query page (format "~a [data-face=\"keyword\"]" (line-selector 1)))))))
  (check-equal? 9 (views:point v))
  (buffers:remove-span! (buffers:layer b words) '((face . keyword)))
  (settle!))

(test "under a text scale the columns widen with the text"
  (let ([before (rectangle-width (box (cell-selector 1 "margin")))])
    (views:set-text-scale! b 2)
    (settle!)
    (check (near? (* before (expt 1.2 2)) (rectangle-width (box (cell-selector 1 "margin")))))
    (views:set-text-scale! b #f)
    (settle!)))

(define (column) (let-values ([(column line) (views:hscroll v (test-browser:client page))]) column))

;; A hand's scroll is reported once it comes to rest.
(define (wheel! dx dy)
  (let ([view (box (view-selector))] [left (view-js "view.scrollLeft")] [top (view-js "view.scrollTop")])
    (test-browser:call
      (lambda ()
        (page-wheel! page (make-point (+ (rectangle-x view) (/ (rectangle-width view) 2)) (+ (rectangle-y view) 40)) dx dy)))
    (test-runner:wait-until (lambda () (not (and (= left (view-js "view.scrollLeft")) (= top (view-js "view.scrollTop"))))))
    (settle!)))

(test "where lines do not wrap, the cells stay at the view's edge however far it scrolls sideways, over a background, and move with their lines down"
  (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
  (settle!)
  (let ([edge (+ (view-left) (padding-end))])
    (check (near? edge (rectangle-x (box (cell-selector 2 "marks")))))
    (test-browser:press! page "C-n C-n C-e")
    (test-runner:wait-until (lambda () (> (view-js "view.scrollLeft") 1000)))
    (settle!)
    (check (near? edge (rectangle-x (box (cell-selector 3 "marks")))))
    (check (near? edge (rectangle-x (box (cell-selector 2 "marks")))))
    (check (not (equal? "rgba(0, 0, 0, 0)" (style (format "~a .view-gutter-cells" (line-selector 2)) "background-color"))))
    (let ([cursor (box (format "~a .cursor.primary, ~a .cursor-on.primary" (view-selector) (view-selector)))])
      (check (>= (rectangle-x cursor) (- (text-left) 0.5)))))
  (test-browser:press! page "C-a C-p C-p")
  (test-runner:wait-until (lambda () (< (view-js "view.scrollLeft") 1)))
  (settle!)
  (let ([before (rectangle-y (box (cell-selector 4 "marks")))])
    (wheel! 0 40)
    (test-runner:wait-until (lambda () (> (view-js "view.scrollTop") 0)))
    (settle!)
    (let ([top (view-js "view.scrollTop")])
      (check (near? (- before top) (rectangle-y (box (cell-selector 4 "marks")))))
      (check (near? (rectangle-y (box (line-selector 4))) (rectangle-y (box (cell-selector 4 "marks"))))))
    (wheel! 0 -2000)))

(test "the column a sideways scroll names is the text's, counted on a short line, with no gutter in it"
  (let ([char (view-js "(() => { const c = document.createElement('canvas').getContext('2d'); c.font = getComputedStyle(view).font; return c.measureText('0000000000').width / 10; })()")])
    (wheel! (+ (* 3 char) 1) 0)
    (test-runner:wait-until (lambda () (> (column) 0)))
    (check-equal? 3 (column))
    (wheel! -2000 0)))

(test "the region over whole lines does not paint the cells"
  (views:set-mark! v (line-start v 1))
  (views:set-point! v (line-start v 3))
  (settle!)
  (check (not (equal? (style ".region" "background-color") (style (format "~a .view-gutter-cells" (line-selector 2)) "background-color"))))
  (check (not (equal? (style ".region" "background-color") (style (cell-selector 2 "margin") "background-color"))))
  (views:set-mark! v #f)
  (settle!))

(test "when the widest line shrinks, the view's scroll width follows it in one screen"
  (check (> (view-js "view.scrollWidth") (+ (view-js "view.clientWidth") 1000)))
  (let ([doc (buffers:document b)])
    (buffers:replace! b (line-start v 3) (- (line-start v 4) 1) "now short"))
  (settle!)
  (check (<= (view-js "view.scrollWidth") (+ (view-js "view.clientWidth") 1))))

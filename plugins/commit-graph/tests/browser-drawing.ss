(import (tuna) (test) (test-browser) (test-runner) (cdp page) (design-tokens) (buffers) (document) (views) (layout) (commit-graph))

(define page (test-browser:open (page-options [width 1200] [height 700] [color-scheme (color-scheme light)])))

(define (direct id) (commit-graph:edge id (commit-graph:edge-kind direct)))

(define rows
  (commit-graph:layout
    (list (commit-graph:node "m" (list (direct "d") (direct "f")) (commit-graph:mark head))
          (commit-graph:node "f" (list (direct "b")) #f)
          (commit-graph:node "d" (list (direct "b")) #f)
          (commit-graph:node "b" '() #f))))

(buffers:define-kind line)

(buffers:define-kind body)

;; Rows as a log draws them: the hash, the graph, the summary; the second
;; row has a body far taller than the view.
(define (show! hash)
  (let* ([indent (+ 1 (string-length hash))]
         [row-line (lambda (r subject) (line '() hash " " (commit-graph:row r) " " subject "\n"))]
         [b (buffers:make (buffers:free-name "*graph*")
              (apply body '()
                (list (row-line (car rows) "Merge")
                      (row-line (cadr rows) "Feature")
                      (commit-graph:through (cadr rows) (map (lambda (i) (line '() (format "body line ~a\n" i))) (iota 300)) indent)
                      (row-line (caddr rows) "Develop")
                      (row-line (cadddr rows) "Base"))))])
    (views:set-buffer! (layout:selected-view) b)
    (views:set-point! (layout:selected-view) 0)
    (test-browser:wait-for-applied page)
    b))

(define (boxes selector) (test-browser:call (lambda () (map element-box (page-query page selector)))))

(define (near? a b) (< (abs (- a b)) 1))

(test "each row's graph is one SVG a line tall, all in one column as wide as the widest row"
  (show! "abc1234")
  (let ([rs (boxes ".commit-graph-row")])
    (check-equal? 2 (length rs))
    (check (near? (rectangle-x (car rs)) (rectangle-x (cadr rs))))
    (check (near? (rectangle-width (car rs)) (rectangle-width (cadr rs))))
    (check (near? (rectangle-width (car rs)) (rectangle-height (car rs))))))

(define (check-aligned! hash)
  (show! hash)
  (let ([row (car (boxes ".commit-graph-row"))] [lanes (car (boxes ".commit-graph-lanes"))] [through (car (boxes ".commit-graph-through"))])
    (check (near? (rectangle-x row) (rectangle-x lanes)))
    (check (near? (rectangle-width row) (rectangle-width lanes)))
    (check (near? (rectangle-height through) (rectangle-height lanes)))))

(test "the lanes beside a body stand where the row's lanes stand, for a short hash and a long one"
  (check-aligned! "abc1234")
  (check-aligned! "abc1234def567"))

(test "four screens into a long body, its lanes are still drawn beside the lines in view"
  (let* ([b (show! "abc1234")] [v (layout:selected-view)] [doc (buffers:document b)])
    (let loop ([p 0])
      (if (and (char? (document:token doc p)) (string=? "body line 160" (document:text doc p (+ p 13))))
          (begin (views:set-point! v p) (views:scroll-to! v p (views:align top)))
          (loop (+ p 1))))
    (test-browser:wait-for-applied page)
    (let* ([lanes (car (boxes ".commit-graph-lanes"))] [lines (boxes (format "[data-view=\"~a\"]" (views:id v)))]
           [shown (car lines)])
      (check-equal? "body line 160" (test-browser:call (lambda () (element-text (find (lambda (e) (near? (rectangle-y (element-box e)) (rectangle-y shown))) (page-query page ".line"))))))
      (check (< (rectangle-y lanes) (rectangle-y shown)))
      (check (> (+ (rectangle-y lanes) (rectangle-height lanes)) (+ (rectangle-y shown) (rectangle-height shown)))))))

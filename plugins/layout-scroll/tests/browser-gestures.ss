(import (tuna) (test) (test-runner) (test-browser) (cdp page) (layout) (layout-scroll) (views) (buffers) (document))

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(define (lines name n)
  (apply string-append (map (lambda (i) (format "~a ~a\n" name (+ i 1))) (iota n))))

(define (fresh name n) (views:make (buffers:make (buffers:free-name name) (lines name n))))

(define (atom view . attributes)
  (views:view (cons* (cons 'view (views:id view)) (cons 'buffer (buffers:name (views:buffer view))) attributes)))

(define (show! attributes . items)
  (let ([n (document:length (buffers:document layout:buffer))])
    (buffers:replace! layout:buffer 1 (- n 1)
      (document:from-datum (layout:region '((other-view . #t)) (apply layout-scroll:container attributes items)))))
  (layout:select! (car (layout:views)))
  (test-browser:wait-for-applied page))

(define (box e) (test-browser:call (lambda () (element-box e))))

(define (strip-box) (box (car (test-browser:call (lambda () (page-query page ".layout-strip"))))))

(define (item-boxes) (map box (test-browser:call (lambda () (page-query page ".layout-strip > .strip-item")))))

(define (near? a b) (< (abs (- a b)) 1))

(define (wheel! at dx dy)
  (test-browser:call (lambda () (page-wheel! page at dx dy))))

(define (middle r) (make-point (+ (rectangle-x r) (/ (rectangle-width r) 2)) (+ (rectangle-y r) (/ (rectangle-height r) 2))))

(test "a wheel that leaves a row strip between columns snaps it to a column's edge, and the focus moves to the column it settles on"
  (let ([a (fresh "a" 5)] [b (fresh "b" 5)] [c (fresh "c" 5)] [d (fresh "d" 5)])
    (show! '() (atom a '(size . 1/2)) (atom b '(size . 1/2)) (atom c '(size . 1/2)) (atom d '(size . 1/2)))
    (wheel! (middle (strip-box)) 700 0)
    (test-runner:wait-until (lambda () (not (eq? a (layout:selected-view)))))
    (let ([s (strip-box)])
      (check (exists (lambda (r) (or (near? (rectangle-x r) (rectangle-x s))
                                     (near? (+ (rectangle-x r) (rectangle-width r)) (+ (rectangle-x s) (rectangle-width s)))))
                     (item-boxes))))))

(test "a wheel down over a view at its end in a column strip goes on to scroll the strip"
  (let ([a (fresh "a" 3)] [b (fresh "b" 3)] [c (fresh "c" 3)])
    (show! '((direction . column)) (atom a '(size . 1/2)) (atom b '(size . 1/2)) (atom c '(size . 1/2)))
    (let ([top (rectangle-y (car (item-boxes)))])
      (wheel! (middle (car (item-boxes))) 0 500)
      (test-runner:wait-until (lambda () (< (rectangle-y (car (item-boxes))) (- top 1)))))))

(import (tuna) (test) (test-browser) (test-runner) (cdp page) (keys) (views) (layout) (options) (files) (dired) (editing) (buffers) (document)
        (markdown) (flash) (flash-test))

(keys:bind! keys:global "C-c ;" flash:jump)

(options:set! views:wrap-lines #f)

(define folder (string-append (getenv "HOME") "/listing/"))

(define long-name (string-append (make-string 200 #\z) "-fox-" (make-string 20 #\z)))

(mkdir folder)

(for-each (lambda (name) (call-with-output-file (string-append folder name) (lambda (p) (put-string p "x\n"))))
          (list "bar.txt" "fob.scm" "foo.txt" long-name))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(dired:open folder)

(test-browser:wait-for-applied page)

(define v (layout:selected-view))

(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))

(define (view-box) (box (format "#view-~a" (views:id v))))

(define (labelled-names)
  (test-browser:call (lambda () (map element-text (page-query page ".dired-name:has([data-flash-label])")))))

(define (labels-on-screen?)
  (let* ([view (view-box)] [left (rectangle-x view)] [right (+ left (rectangle-width view))])
    (for-all (lambda (b) (and (<= left (rectangle-x b)) (<= (+ (rectangle-x b) (rectangle-width b)) right)))
             (test-browser:call (lambda () (map element-box (page-query page "[data-flash-label]")))))))

(define (jump-labels!)
  (test-browser:press! page "C-c ; f o")
  (test-runner:wait-until (lambda () (pair? (labelled-names))))
  (labelled-names))

(define (quit!)
  (check (flash-test:prompt (test-browser:client page)))
  (check-equal? '() (test-runner:reports-during (lambda () (test-browser:press! page "C-g"))))
  (check-equal? #f (flash-test:prompt (test-browser:client page)))
  (test-browser:wait-for-applied page))

(define (column) (let-values ([(column line) (views:hscroll v (test-browser:client page))]) column))

(test "with lines not wrapping, a jump in a listing labels the names that match on screen, though each is drawn after columns of other text"
  (check-equal? '("fob.scm" "foo.txt") (jump-labels!))
  (check (labels-on-screen?))
  (quit!))

;; The long name runs far past the right edge, so a scroll to its end
;; takes the short names past the left edge and brings its fox in.
(test "after a sideways scroll by hand, only the names on screen are labelled"
  (let ([view (view-box)] [before (column)])
    (test-browser:call
      (lambda ()
        (page-wheel! page (make-point (+ (rectangle-x view) (/ (rectangle-width view) 2)) (+ (rectangle-y view) 40))
                     100000 0)))
    (test-runner:wait-until (lambda () (not (= before (column)))))
    (test-browser:wait-for-applied page)
    (check-equal? (list long-name) (jump-labels!))
    (check (labels-on-screen?))
    (quit!)))

(test "in a file whose view follows point sideways, only the matches on screen are labelled"
  (let ([b (buffers:make (buffers:free-name "code")
             (string-append "(define (foo x)\n  (for-each fob x))\n;; far " (make-string 300 #\y) " fox end\n"))])
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)
    (test-browser:press! page "M-> C-p C-e")
    (test-runner:wait-until (lambda () (> (column) 0)))
    (test-browser:wait-for-applied page)
    (test-browser:press! page "C-c ; f o")
    (test-runner:wait-until
      (lambda () (pair? (test-browser:call (lambda () (page-query page "[data-flash-label]"))))))
    (check-equal? 1 (length (test-browser:call (lambda () (page-query page "[data-flash-label]")))))
    (check (exists (lambda (text) (string=? " fox end" (substring text (- (string-length text) 8) (string-length text))))
                   (test-browser:call (lambda () (map element-text (page-query page ".line:has([data-flash-label])"))))))
    (check (labels-on-screen?))
    (quit!)))

(define (labels) (test-browser:call (lambda () (page-query page "[data-flash-label]"))))

;; A line longer than a segment is drawn in segments near the view's
;; columns and a gap for the rest; an edit since the page's report makes
;; views ask the page what it shows.
(test "a match in the undrawn rest of a line longer than a segment gets no label until the view reaches it"
  (let ([b (buffers:make (buffers:free-name "long") (string-append (make-string 1200 #\x) " fox\nnext\n"))])
    (layout:switch-to-buffer b)
    (test-browser:press! page "M-<")
    (test-runner:wait-until (lambda () (= 0 (column))))
    (test-browser:wait-for-applied page)
    (buffers:insert! b (document:line-start (buffers:document b) 2) "z")
    (test-browser:wait-for-applied page)
    (test-browser:press! page "C-c ; f o")
    (check-equal? "Flash [fo] (0): " (keys:prompt (test-browser:client page)))
    (check-equal? '() (labels))
    (quit!)
    (test-browser:press! page "C-e")
    (test-runner:wait-until (lambda () (> (column) 0)))
    (test-browser:wait-for-applied page)
    (test-browser:press! page "C-c ; f o")
    (test-runner:wait-until (lambda () (pair? (labels))))
    (check-equal? 1 (length (labels)))
    (check (labels-on-screen?))
    (quit!)))

;; A table is drawn whole, and its cells are lines inside it.
(test "in a table wider than the view, the matches in its first column are labelled"
  (let ([b (buffers:make (buffers:free-name "table")
             (apply flash-test:page '()
               (markdown:blocks
                 (string-append "| Name | Value |\n|------|-------|\n| fox | " (make-string 300 #\y) " |\n| fob | "
                                (make-string 300 #\z) " |\n"))))])
    (layout:switch-to-buffer b)
    (test-browser:press! page "M-<")
    (test-browser:wait-for-applied page)
    (test-browser:press! page "C-c ; f o")
    (test-runner:wait-until (lambda () (pair? (labels))))
    (check-equal? 2 (length (labels)))
    (check (labels-on-screen?))
    (quit!)))

(import (tuna) (test) (test-runner) (test-browser) (cdp page) (web) (tables) (design-tokens) (views) (layout) (layout-split) (buffers) (faces))

(define page (test-browser:open (page-options [width 1200] [height 900] [color-scheme (color-scheme light)])))

(buffers:define-layer test-faces)

;; A rule on an element inside the view that sizes text from a type
;; token, as a kind's stylesheet does.
(define stylesheet (string-append (getenv "HOME") "/text-scale.css"))

(call-with-output-file stylesheet
  (lambda (p)
    (put-string p ".view [data-face=\"keyword\"] { font-size: var(--tuna-font-size-6); }\n:root { --text-scale-test: loaded; }\n"))
  'replace)

(tables:set! web:stylesheets 'text-scale-test stylesheet)

(define b (buffers:make (buffers:free-name "scaled") "one two three four five six seven eight nine ten\n"))

(buffers:add-span! (buffers:layer b test-faces) 0 3 (list (cons 'face faces:keyword)))
(buffers:add-span! (buffers:layer b test-faces) 4 7 (list (cons 'face faces:string)))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(test-browser:press! page "C-x 3")

(define other (find (lambda (w) (not (eq? w v))) (layout:views)))

(views:set-buffer! other (buffers:make (buffers:free-name "plain") "plain\n"))

(test-runner:wait-until
  (lambda ()
    (equal? "loaded" (test-browser:call (lambda () (element-style (car (page-query page "html")) "--text-scale-test"))))))

(test-browser:wait-for-applied page)

(define (pixels s) (string->number (substring s 0 (- (string-length s) 2))))

(define (font-size selector)
  (test-browser:call (lambda () (pixels (element-style (car (page-query page selector)) "font-size")))))

(define (sizes)
  (list (font-size (format "#view-~a" (views:id v)))
        (font-size (format "#view-~a [data-face=\"keyword\"]" (views:id v)))
        (font-size (format "#view-~a" (views:id other)))))

(define (near? a b) (< (abs (- a b)) 0.05))

(test "a scaled buffer's view draws its text at the code size times the scale, text a rule sizes from a type token inside it too, and another buffer's view not"
  (let ([before (sizes)])
    (views:set-text-scale! b 2)
    (test-browser:wait-for-applied page)
    (let ([after (sizes)])
      (check (near? (* 1.44 (car before)) (car after)))
      (check (near? (* 1.44 (cadr before)) (cadr after)))
      (check (near? (caddr before) (caddr after))))
    (views:set-text-scale! b #f)
    (test-browser:wait-for-applied page)
    (check-equal? before (sizes))))

(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))

;; The columns that fit, from the width of the view's lines and of three
;; characters drawn in the view's own font, so each state is checked
;; against the page as it is, never against a report that may be stale.
(define (fitting-columns)
  (let ([lines (box (format "#view-~a .view-lines" (views:id v)))]
        [three (box (format "#view-~a [data-face=\"string\"]" (views:id v)))])
    (floor (/ (rectangle-width lines) (/ (rectangle-width three) 3)))))

(define (reported-columns) (let-values ([(c r) (views:body-size v (test-browser:client page))]) c))

(define (reported-fit?) (let ([c (reported-columns)]) (and c (<= (abs (- c (fitting-columns))) 1))))

(test "the page reports the cells that fit the view again after its scale changes"
  (test-runner:wait-until reported-fit?)
  (let ([columns (reported-columns)])
    (views:set-text-scale! b 4)
    (test-runner:wait-until (lambda () (and (< (reported-columns) columns) (reported-fit?))))
    (check (< (abs (- (* (reported-columns) (expt 1.2 4)) columns)) (* 0.1 columns)))
    (views:set-text-scale! b #f)
    (test-runner:wait-until (lambda () (and (eqv? (reported-columns) columns) (reported-fit?))))))

(test "C-x C-+ typed in the browser scales the buffer's view, not the browser's page"
  (let ([before (car (sizes))] [width (lambda () (test-browser:call (lambda () (rectangle-width (element-box (car (page-query page "html")))))))])
    (let ([page-width (width)])
      (test-browser:press! page "C-x C-+")
      (check (near? (* 1.2 before) (car (sizes))))
      (check-equal? page-width (width)))
    (views:set-text-scale! b #f)
    (test-browser:wait-for-applied page)))

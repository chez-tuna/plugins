(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp page) (proced) (proced-test) (system-processes)
        (processes) (buffers) (document) (views) (layout) (options) (echo-area) (minibuffer) (completion)
        (command-picker) (header-line) (design-tokens))

(define page (test-browser:open (page-options [width 1000] [height 700] [color-scheme (color-scheme light)])))

(define busy (proced-test:start-busy!))
(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 2)))

(proced-test:only-ours!)

(options:set! proced:format (list proced:pid proced:cpu proced:memory proced:args))

(layout:select! (car (layout:views)))
(views:with-view (layout:selected-view) (proced:show))
(proced-test:wait-for-rows 3)
(proced-test:wait-for-rewrite)
(test-browser:wait-for-applied page)

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (box e) (test-browser:call (lambda () (element-box e))))

(define (style e property) (test-browser:call (lambda () (element-style e property))))

(define (attribute e name) (test-browser:call (lambda () (element-attribute e name))))

(define (view-id) (views:id (proced-test:view)))

(define (header-name part)
  (car (query (format ".layout-view:has(> #view-~a) > .header-line [data-part=\"~a\"]" (view-id) part))))

(test "the column names show over their columns, with Emacs's help text as each name's title"
  (check-equal? "mouse-1, mouse-2: sort by attribute -%CPU (descending)" (attribute (header-name "proced:cpu") "title"))
  (let ([name (box (header-name "proced:pid"))] [row (box (car (query (format "#view-~a .line[data-line=\"1\"]" (view-id)))))])
    (check (< (abs (- (rectangle-x name) (+ (rectangle-x row) (* 2 (/ (rectangle-width name) 3))))) (rectangle-width name)))))

(test "a click on a column name sorts by it and leaves point"
  (let ([point (views:point (proced-test:view))])
    (test-browser:click! page (header-name "proced:pid"))
    (test-runner:wait-until (lambda () (equal? (list proced:pid) (buffers:with-buffer (proced-test:buffer) (proced:sort)))))
    (check-equal? point (views:point (proced-test:view)))
    (check (eq? (proced-test:view) (layout:selected-view)))))

(test "the busy process's %CPU cell draws a bar of its share"
  (test-user:press! "s c")
  (proced-test:wait-for-rewrite)
  (test-browser:wait-for-applied page)
  (let ([bars (query (format "#view-~a .proced-bar" (view-id)))])
    (check (pair? bars))
    (check (exists (lambda (b) (not (equal? "none" (style b "background-image")))) bars))))

(test "*Marked Processes* shows the targets while k asks, and goes after"
  (views:set-point! (proced-test:view) (proced-test:cell-position (proced-test:line-of-pid (processes:pid (car sleeps))) 'proced:args))
  (test-browser:press! page "k")
  (test-browser:wait-for-applied page)
  (let ([marked (buffers:find " *Marked Processes*")])
    (check marked)
    (check (pair? (query (format ".layout-view:has(> .view) .header-line"))))
    (check (exists (lambda (v) (eq? (views:buffer v) marked)) (layout:views))))
  (test-browser:press! page "C-g")
  (test-browser:wait-for-applied page)
  (let ([marked (buffers:find " *Marked Processes*")])
    (check (not (exists (lambda (v) (eq? (views:buffer v) marked)) (layout:views))))))

(test "the list scrolls sideways and its header line follows"
  (let* ([long (processes:start "sleep" (list (make-string 300 #\9)) proced-test:ignore-output)])
    (options:set! proced:filter (lambda (row) (or (memv (system-processes:row-pid row) (proced-test:ours))
                                                  (eqv? (system-processes:row-pid row) (processes:pid long)))))
    (proced-test:press-and-wait! "g")
    (test-browser:wait-for-applied page)
    (let* ([name (header-name "proced:args")] [before (rectangle-x (box name))]
           [view (box (car (query (format "#view-~a" (view-id)))))])
      (test-browser:call
        (lambda () (page-wheel! page (make-point (+ (rectangle-x view) 200) (+ (rectangle-y view) 40)) 400 0)))
      (test-runner:wait-until (lambda () (< (rectangle-x (box (header-name "proced:args"))) (- before 100))))
      (check (< (rectangle-x (box (header-name "proced:args"))) (- before 100))))
    (processes:stop! long)))

(test "with a region active over the rows, readings keep the rows the region covers; after C-g the next reading sorts again"
  (options:set! proced:filter (lambda (row) (memv (system-processes:row-pid row) (proced-test:ours))))
  (proced-test:press-and-wait! "g")
  (test-user:press! "C-u - s c")
  (views:set-point! (proced-test:view) (proced-test:line-start 1))
  (test-browser:press! page "C-SPC")
  (test-browser:press! page "C-n C-n")
  (test-browser:wait-for-applied page)
  (let ([order (proced-test:pids)] [region (lambda () (map (lambda (e) (test-browser:call (lambda () (element-text e))))
                                                           (query (format "#view-~a .region" (view-id)))))])
    (let ([covered (region)])
      (proced-test:set-local! proced:descending? #f)
      (proced-test:wait-for-rewrite)
      (proced-test:wait-for-rewrite)
      (test-browser:wait-for-applied page)
      (check-equal? order (proced-test:pids))
      (check (pair? covered))
      (check-equal? (length covered) (length (region))))
    (test-browser:press! page "C-g")
    (proced-test:wait-for-rewrite)
    (check-equal? (processes:pid busy) (car (last-pair (proced-test:pids))))
    (check-equal? (processes:pid busy) (car order))))

(test "with proced:cut-to-view?, each row is cut to the width of the view showing the list, its last column ending in …"
  (let ([long (processes:start "sh" (list "-c" "sleep 600; true" (make-string 300 #\x)) proced-test:ignore-output)])
    (test-runner:wait-until (lambda () (processes:pid long)))
    (proced-test:set-local! proced:filter
      (lambda (row) (and (memv (system-processes:row-pid row) (cons (processes:pid long) (proced-test:ours))) #t)))
    (proced-test:set-local! proced:cut-to-view? #t)
    ;; The list is cut to the view on the page that leads it, the one whose
    ;; input moved point last.
    (test-browser:press! page "n")
    (proced-test:press-and-wait! "g")
    (proced-test:wait-for-rewrite)
    (let-values ([(columns rows) (views:body-size (proced-test:view) (test-browser:client page))])
      (check (for-all (lambda (line) (<= (string-length line) columns)) (proced-test:lines)))
      (check (exists (lambda (line) (char=? #\… (string-ref line (- (string-length line) 1)))) (proced-test:lines))))
    (processes:stop! long)))

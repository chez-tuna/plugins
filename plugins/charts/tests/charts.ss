(import (tuna) (test) (test-runner) (test-user) (charts) (charts-test) (metrics) (sampler) (buffers) (document) (views)
        (layout) (layout-split) (keys) (options) (json) (haml) (timeseries) (machine) (echo-area) (minibuffer) (completion) (command-picker))

(define loads
  (charts:chart
    (title "Load")
    (range 0 1)
    (series (lambda () (list (charts:series "" charts-test:load #f))))
    (limits (lambda () '(("crit" . 0.9))))))

(define (show-charts! name chart groups)
  (let ([b (buffers:make (buffers:free-name name) "intro\n")])
    (for-each (lambda (group) (buffers:insert! b (- (document:length (buffers:document b)) 1) (charts:atom (list (cons 'group group)))))
              groups)
    (for-each (lambda (p) (charts:set-chart! b (document:token (buffers:document b) p) chart)) (atom-positions b))
    (layout:switch-to-buffer b)
    (test-user:settle)
    b))

(define (atom-positions b)
  (let ([doc (buffers:document b)])
    (filter (lambda (p) (let ([t (document:token doc p)]) (and (document:node? t) (document:atom? t))))
            (iota (document:length doc)))))

(define (view) (layout:selected-view))

(define (chart-elements)
  (filter (lambda (e) (test-user:element-attribute e "chart")) (test-user:elements (test-user:screen) "charts-atom")))

(define (chart-of view)
  (let ([e (find (lambda (e) (let ([c (test-user:element-attribute e "connect")])
                                (and c (string=? (number->string (views:id view)) (car (split c))))))
                 (chart-elements))])
    (and e (string->json (test-user:element-attribute e "chart")))))

(define (split s)
  (let loop ([cs (string->list s)] [word '()] [acc '()])
    (cond
      [(null? cs) (reverse (cons (list->string (reverse word)) acc))]
      [(char=? (car cs) #\space) (loop (cdr cs) '() (cons (list->string (reverse word)) acc))]
      [else (loop (cdr cs) (cons (car cs) word) acc)])))

(define (field json name) (cdr (assoc name json)))

(define (series-names chart) (map (lambda (s) (field s "name")) (vector->list (field chart "series"))))

(define (wanted?) (charts-test:wanted-by-charts? charts-test:ticks))

(define (remove-duplicates items)
  (fold-right (lambda (x kept) (if (member x kept) kept (cons x kept))) '() items))

(define (holds? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(test "a drawn chart atom of every label set, alone in its buffer, wants its metric's source every charts:interval and fills"
  (let ([b (show-charts! "alone" loads '(""))])
    (check (wanted?))
    (check-equal? 2 (cdr (assoc '(charts) (sampler:wants charts-test:ticks))))
    (charts-test:wait-for-readings 1)
    (test-user:settle)
    (let ([chart (chart-of (view))])
      (check-equal? "line" (field chart "kind"))
      (check-equal? #f (assoc "title" chart))
      (check-equal? "ratio" (field chart "unit"))
      (check-equal? '(("min" . 0.0) ("max" . 1.0)) (field chart "range"))
      (check-equal? 60.0 (- (field chart "end") (field chart "start")))
      (check-equal? '("a" "b") (series-names chart))
      (check (for-all (lambda (s) (> (vector-length (field s "points")) 0)) (vector->list (field chart "series"))))
      (check-equal? '#((("label" . "crit") ("value" . 0.9))) (field chart "limits")))
    (buffers:kill! b)))

(define cores
  (charts:chart
    (title "CPU")
    (range 0 1)
    (series (lambda () (list (charts:series "core" machine:cpu-core-usage #f))))))

(test "a chart of every core of the machine, alone in a buffer, reads the machine and fills, a series per core"
  (let ([b (show-charts! "cores" cores '(""))])
    (check (exists (lambda (w) (equal? (car w) '(charts))) (sampler:wants machine:cpu)))
    (test-runner:wait-until
      (lambda ()
        (test-user:settle)
        (let ([chart (chart-of (view))])
          (and chart (pair? (series-names chart))
               (for-all (lambda (s) (> (vector-length (field s "points")) 0)) (vector->list (field chart "series")))))))
    (check (for-all (lambda (name) (string=? "core " (substring name 0 5))) (series-names (chart-of (view)))))
    (buffers:kill! b)
    (check (not (exists (lambda (w) (equal? (car w) '(charts))) (sampler:wants machine:cpu))))))

(options:set! charts:interval 0.2)

(test "a reading changes the drawing; keys with no reading between them leave it as it was"
  (let ([b (show-charts! "readings" loads '(""))])
    (charts-test:wait-for-readings 1)
    (test-user:settle)
    (let ([before (chart-of (view))])
      (charts-test:wait-for-readings 2)
      (test-user:settle)
      (check (> (field (chart-of (view)) "end") (field before "end"))))
    (options:set! charts:interval 3600)
    (sampler:read-now! charts-test:ticks)
    (charts-test:wait-for-readings 1)
    (test-user:settle)
    (let ([before (test-user:element-attribute (car (chart-elements)) "chart")])
      (test-user:press! "C-n C-p C-n")
      (check-equal? before (test-user:element-attribute (car (chart-elements)) "chart")))
    (options:set! charts:interval 0.2)
    (buffers:kill! b)))

(test "an atom scrolled out of every drawn range, or a view showing another buffer, wants nothing; drawn again, it wants again"
  (let ([b (show-charts! "scrolled" loads '(""))])
    (buffers:insert! b (- (document:length (buffers:document b)) 1) (apply string-append (make-list 3000 "line\n")))
    (test-user:settle)
    (check (wanted?))
    (views:scroll-to! (view) (- (document:length (buffers:document b)) 2) (views:align bottom))
    (test-user:settle)
    (test-runner:wait-until (lambda () (not (wanted?))))
    (views:scroll-to! (view) 1 (views:align top))
    (test-user:settle)
    (test-runner:wait-until wanted?)
    (layout:switch-to-buffer (buffers:make (buffers:free-name "elsewhere") ""))
    (test-user:settle)
    (test-runner:wait-until (lambda () (not (wanted?))))
    (layout:switch-to-buffer b)
    (test-user:settle)
    (test-runner:wait-until wanted?)
    (buffers:kill! b)
    (test-user:settle)
    (check (not (wanted?)))))

(test "an edit that deletes the atom takes back the want, as a kill does"
  (let ([b (show-charts! "edited" loads '(""))])
    (check (wanted?))
    (let ([p (car (atom-positions b))])
      (buffers:replace! b p (+ p 1) ""))
    (check (not (wanted?)))
    (test-user:settle)
    (check (not (wanted?)))
    (buffers:kill! b)))

(test "a window that ends in the past wants nothing; = makes it follow now at charts:window-seconds"
  (let ([b (show-charts! "past" loads '(""))])
    (check (wanted?))
    (charts:set-window! (view) "" 60 (- (timeseries-now) 1000))
    (check (not (wanted?)))
    (views:set-point! (view) (car (atom-positions b)))
    (test-user:press! "=")
    (check (wanted?))
    (let-values ([(seconds end) (charts:window (view) "")])
      (check-equal? '(60 #f) (list seconds end)))
    (buffers:kill! b)))

(test "+ and - halve and double the window of the chart at point, down to 10 s and up to what its series keep, keeping its end"
  (let ([b (show-charts! "zoom" loads '("g"))] [t (timeseries-now)])
    (metrics:record! charts-test:load '("old") 0.1 (- t 500))
    (metrics:record! charts-test:load '("old") 0.1 (- t 499))
    (views:set-point! (view) (car (atom-positions b)))
    (test-user:press! "+")
    (let-values ([(seconds end) (charts:window (view) "g")]) (check-equal? '(30 #f) (list seconds end)))
    (test-user:press! "+ +")
    (let-values ([(seconds end) (charts:window (view) "g")]) (check (= 10 seconds)))
    (test-user:press! "-")
    (let-values ([(seconds end) (charts:window (view) "g")]) (check (= 20 seconds)))
    (test-user:press! "- - - - - -")
    (let-values ([(seconds end) (charts:window (view) "g")])
      (check (< 495 seconds 510))
      (check-equal? #f end))
    (charts:set-window! (view) "g" 40 (- t 100))
    (test-user:press! "+")
    (let-values ([(seconds end) (charts:window (view) "g")])
      (check (= 20 seconds))
      (check-equal? (- t 100) end))
    (buffers:kill! b)))

(test "with point on no chart, zooming acts on every group of the buffer's charts; the default group is untouched"
  (let ([b (show-charts! "groups" loads '("one" "two"))])
    (views:set-point! (view) 1)
    (views:with-view (view) (charts:zoom-in))
    (let-values ([(one end) (charts:window (view) "one")] [(two end2) (charts:window (view) "two")] [(other end3) (charts:window (view) "")])
      (check-equal? '(30 30 60) (list one two other)))
    (buffers:kill! b)))

(test "two views of one buffer have their own windows and hover groups"
  (let* ([b (show-charts! "two views" loads '(""))]
         [left (view)]
         [right (layout-split:split-view! left (layout-split:direction row))])
    (test-user:settle)
    (charts:set-window! left "" 30 #f)
    (test-user:settle)
    (check-equal? 30.0 (let ([c (chart-of left)]) (- (field c "end") (field c "start"))))
    (check-equal? 60.0 (let ([c (chart-of right)]) (- (field c "end") (field c "start"))))
    (check-equal? 2 (length (remove-duplicates (map (lambda (e) (test-user:element-attribute e "connect")) (chart-elements)))))
    (layout:delete-part! (layout:view-node right))
    (buffers:kill! b)))

(define mixed
  (charts:chart
    (series (lambda () (list (charts:series "load" charts-test:load '("a")) (charts:series "heat" charts-test:heat '()))))))

(test "a chart whose series have different units is reported once and draws no chart"
  (let* ([reports (test-runner:reports-during (lambda () (show-charts! "mixed" mixed '("")) (test-user:press! "C-n C-p")))]
         [b (views:buffer (view))])
    (check-equal? '("series of one chart have different units") (map condition-message reports))
    (check-equal? '() (chart-elements))
    (check-equal? 1 (length (test-user:elements (test-user:screen) "charts-atom")))
    (buffers:kill! b)))

(define quiet
  (charts:chart
    (series (lambda () (list (charts:series "nothing yet" charts-test:load '("absent")))))))

(test "a series with no points is still named"
  (let ([b (show-charts! "quiet" quiet '(""))])
    (charts-test:wait-for-readings 1)
    (test-user:settle)
    (let ([chart (chart-of (view))])
      (check-equal? '("nothing yet") (series-names chart))
      (check-equal? '#() (field (vector-ref (field chart "series") 0) "points")))
    (buffers:kill! b)))

(define a-or-c
  (charts:chart
    (series (lambda () (list (charts:series "" charts-test:load (lambda (labels) (and (member labels '(("a") ("c"))) #t))))))))

(test "a series whose labels are a predicate draws each label set it accepts, found again at each draw"
  (let ([b (show-charts! "chosen" a-or-c '(""))])
    (check (wanted?))
    (charts-test:wait-for-readings 1)
    (test-user:settle)
    (check-equal? '("a") (series-names (chart-of (view))))
    (charts-test:set-loads! '(("a" . 0.25) ("b" . 0.5) ("c" . 0.75)))
    (charts-test:wait-for-readings 1)
    (test-user:settle)
    (check-equal? '("a" "c") (series-names (chart-of (view))))
    (charts-test:set-loads! '(("a" . 0.25) ("b" . 0.5)))
    (buffers:kill! b)))

(define (breaks-of chart name)
  (vector-length (field (find (lambda (s) (equal? name (field s "name"))) (vector->list (field chart "series"))) "breaks")))

(test "a series that drops out of the readings, and comes back, breaks where it was absent; the others do not"
  (let ([b (show-charts! "breaks" loads '(""))])
    (charts-test:wait-for-readings 2)
    (test-user:settle)
    (let ([before (chart-of (view))])
      (charts-test:set-loads! '(("a" . 0.25)))
      (charts-test:wait-for-readings 3)
      (charts-test:set-loads! '(("a" . 0.25) ("b" . 0.5)))
      (charts-test:wait-for-readings 2)
      (test-user:settle)
      (let ([after (chart-of (view))])
        (check-equal? (+ 1 (breaks-of before "b")) (breaks-of after "b"))
        (check-equal? (breaks-of before "a") (breaks-of after "a"))))
    (buffers:kill! b)))

(test "charts:show-metric shows *Chart: NAME*, one chart of the metric's label set, and selects it; by keys it reads both"
  (charts:show-metric charts-test:load '("a"))
  (test-user:settle)
  (check-equal? "*Chart: charts-test:load*" (buffers:name (views:buffer (view))))
  (test-runner:wait-until (lambda () (test-user:settle) (let ([c (chart-of (view))]) (and c (equal? '("a") (series-names c))))))
  (test-user:press! "q")
  (test-user:press! "M-x")
  (test-user:type! "charts:show-metric")
  (test-user:press! "RET")
  (test-user:type! "charts-test:load")
  (test-user:press! "RET")
  (test-user:type! "b")
  (test-user:press! "RET")
  (check-equal? "*Chart: charts-test:load*" (buffers:name (views:buffer (view))))
  (test-runner:wait-until (lambda () (test-user:settle) (equal? '("b") (series-names (chart-of (view))))))
  (buffers:kill! (views:buffer (view))))

(test "a chart is an expression, made at run time, its clauses evaluated in the order written"
  (let* ([order '()]
         [note (lambda (clause value) (set! order (cons clause order)) value)]
         [c (charts:chart (limits (note 'limits list)) (title (note 'title "T")) (series (note 'series list)))])
    (check (charts:chart? c))
    (check-equal? '(limits title series) (reverse order))))

(test "set-chart! takes only a chart atom of the buffer it names, not one of another buffer at the same place"
  (let ([a (buffers:make (buffers:free-name "one") "")] [b (buffers:make (buffers:free-name "two") "")])
    (buffers:insert! a 1 (charts:atom '()))
    (buffers:insert! b 1 (charts:atom '()))
    (check-raises assertion-violation? (charts:set-chart! a (document:token (buffers:document b) 1) loads))
    (charts:set-chart! a (document:token (buffers:document a) 1) loads)
    (buffers:kill! a)
    (buffers:kill! b)))

(define (spare-wanted?) (charts-test:wanted-by-charts? charts-test:spares))

(test "M-x charts:show-metric charts a labelled metric nothing reads yet, every label set, asking only for the metric, and it fills"
  (check-equal? '() (metrics:label-sets charts-test:spare))
  (check-equal? '() (sampler:wants charts-test:spares))
  (test-user:press! "M-x")
  (test-user:type! "charts:show-metric")
  (test-user:press! "RET")
  (test-user:type! "charts-test:spare")
  (test-user:press! "RET")
  (check-equal? "*Chart: charts-test:spare*" (buffers:name (views:buffer (view))))
  (check (spare-wanted?))
  (test-runner:wait-until
    (lambda () (test-user:settle) (let ([c (chart-of (view))]) (and c (equal? '("x" "y") (series-names c))))))
  (test-user:press! "q"))

(test "once a labelled metric has series, show-metric offers every label set first, then each label set"
  (test-user:press! "M-x")
  (test-user:type! "charts:show-metric")
  (test-user:press! "RET")
  (test-user:type! "charts-test:spare")
  (test-user:press! "RET")
  (test-user:press! "RET")
  (test-runner:wait-until
    (lambda () (test-user:settle) (equal? '("x" "y") (series-names (chart-of (view))))))
  (test-user:press! "q")
  (test-user:press! "M-x")
  (test-user:type! "charts:show-metric")
  (test-user:press! "RET")
  (test-user:type! "charts-test:spare")
  (test-user:press! "RET")
  (test-user:type! "y")
  (test-user:press! "RET")
  (test-runner:wait-until
    (lambda () (test-user:settle) (equal? '("y") (series-names (chart-of (view))))))
  (buffers:kill! (views:buffer (view)))
  (check (not (spare-wanted?))))

(test "a chart needs a chart atom, a chart and a buffer; a range must be finite and rising"
  (let ([b (buffers:make (buffers:free-name "plain") "text\n")])
    (check-raises assertion-violation? (charts:set-chart! b (document:token (buffers:document b) 0) loads))
    (check-raises assertion-violation? (charts:set-chart! b 'node loads))
    (check-raises assertion-violation? (charts:series "x" 'load '()))
    (check-raises assertion-violation? (charts:series "x" charts-test:load 'labels))
    (check-raises assertion-violation? (charts:chart (range 1 0) (series list)))
    (check (charts:chart? loads))
    (check (charts:series? (charts:series "a" charts-test:load '("a"))))
    (buffers:kill! b)))

(test "a killed chart buffer is collected"
  (let ([shown (weak-cons (show-charts! "collected" loads '("")) '())])
    (charts-test:wait-for-readings 1)
    (buffers:kill! (car shown))
    (test-user:settle)
    (test-runner:wait-until
      (lambda ()
        (test-runner:collect-garbage)
        (bwp-object? (car shown))))))

(test "a chart's series key names each series with its swatch and newest value, in the series' unit"
  (metrics:record! charts-test:heat '() 40.0)
  (let ([key (html->string (charts:series-key (charts:chart (title "Heat")
                                                (series (lambda () (list (charts:series "heat" charts-test:heat '())))))))])
    (check (string? key))
    (check (holds? key "charts-swatch"))
    (check (holds? key "data-series=\"0\""))
    (check (holds? key "heat"))
    (check (holds? key "40 °C"))))

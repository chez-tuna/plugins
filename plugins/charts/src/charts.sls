#!tuna
(import (metrics) (sampler) (buffers) (document) (views) (layout) (keys) (commands) (modes) (ask) (options) (hooks)
        (tables) (haml) (web) (json))

(define %self (current-owner))

(define-record-type (%chart %make-chart chart?)
  (sealed #t)
  (fields title kind series-procedure range limits-procedure))

(define-record-type (%series %make-series series?)
  (sealed #t)
  (fields name metric labels))

(define (series name metric labels)
  (unless (string? name) (assertion-violation 'charts:series "not a string" name))
  (unless (metrics:metric? metric) (assertion-violation 'charts:series "not a metric" metric))
  (unless (or (not labels) (list? labels) (procedure? labels))
    (assertion-violation 'charts:series "not a list of labels, a predicate or #f" labels))
  (%make-series name metric labels))

(define (%finite? x) (and (real? x) (finite? x)))

(define (%make-checked-chart title kind series range-min range-max limits)
  (unless (or (not title) (string? title)) (assertion-violation 'charts:chart "not a string" title))
  (unless (procedure? series) (assertion-violation 'charts:chart "not a procedure" series))
  (unless (or (not limits) (procedure? limits)) (assertion-violation 'charts:chart "not a procedure" limits))
  (unless (or (not range-min) (and (%finite? range-min) (%finite? range-max) (< range-min range-max)))
    (assertion-violation 'charts:chart "not a range" range-min range-max))
  (%make-chart title kind series (and range-min (cons range-min range-max)) limits))

;; Each clause's expressions are bound in the order written, so they are
;; evaluated in that order whatever the constructor's argument order.
(define-syntax chart
  (lambda (x)
    (define (clause-name c)
      (syntax-case c ()
        [(k . rest) (and (identifier? #'k) (memq (syntax->datum #'k) '(title kind series range limits))) (syntax->datum #'k)]
        [_ (syntax-violation 'charts:chart "not a clause: title, kind, series, range or limits" x c)]))
    (define (clause-expressions name c)
      (syntax-case c ()
        [(_ k) (eq? name 'kind)
         (if (and (identifier? #'k) (memq (syntax->datum #'k) '(line area stacked-area)))
             '()
             (syntax-violation 'charts:chart "expected (kind line), (kind area) or (kind stacked-area)" x c))]
        [(_ lo hi) (eq? name 'range) (list #'lo #'hi)]
        [(_ e) (memq name '(title series limits)) (list #'e)]
        [_ (syntax-violation 'charts:chart
             (case name
               [(kind) "expected (kind line), (kind area) or (kind stacked-area)"]
               [(range) "expected (range min max)"]
               [else (format "expected (~a expression)" name)])
             x c)]))
    (syntax-case x ()
      [(_ clause ...)
       (let* ([clauses #'(clause ...)]
              [names (map clause-name clauses)]
              [expressions (map clause-expressions names clauses)]
              [temps (map generate-temporaries expressions)])
         (let check ([cs clauses] [ns names])
           (unless (null? cs)
             (when (memq (car ns) (cdr ns)) (syntax-violation 'charts:chart "a clause given twice" x (car cs)))
             (check (cdr cs) (cdr ns))))
         (unless (memq 'series names) (syntax-violation 'charts:chart "a chart needs a series clause" x))
         (let* ([index (lambda (name) (let ([found (memq name names)]) (and found (- (length names) (length found)))))]
                [argument (lambda (name i default)
                            (let ([n (index name)]) (if n (list-ref (list-ref temps n) i) default)))])
           (with-syntax ([((t e) ...) (apply append (map (lambda (ts es) (map list ts es)) temps expressions))]
                         [title (argument 'title 0 #'#f)]
                         [kind (if (index 'kind)
                                   (syntax-case (list-ref clauses (index 'kind)) () [(_ k) #''k])
                                   #''line)]
                         [series (argument 'series 0 #f)]
                         [range-min (argument 'range 0 #'#f)]
                         [range-max (argument 'range 1 #'#f)]
                         [limits (argument 'limits 0 #'#f)])
             #'(let* ([t e] ...) (%make-checked-chart title kind series range-min range-max limits)))))]
      [_ (syntax-violation 'charts:chart "expected (charts:chart clause ...)" x)])))

(define (%positive? v) (and (%finite? v) (positive? v)))

(options:define-option window-seconds 60 %positive?
  "A window's length in seconds until a command changes it.")

(define (%interval-changed seconds) (%follow-drawing!))

(options:define-option interval 2 %positive?
  "Seconds between readings of the sources of live chart atoms." %interval-changed)

(tables:define-table keymap "Keys on a chart atom, and presses, clicks and drags on its chart.")

(define (%chart-atom? t)
  (and (document:node? t) (document:atom? t) (eq? (document:node-kind t) %atom-kind)))

(define (%group node)
  (let ([g (document:node-attribute node 'group "")])
    (if (string? g) g "")))

;; An atom's chart is kept against an anchor just after it, which reports
;; the atom's deletion. A chart whose procedures raised stays failed, so
;; its error is reported once, until its chart is set again.
(define-record-type %entry
  (sealed #t)
  (fields anchor serial (mutable chart) (mutable failed?)))

;; An entry holds an anchor, which holds its buffer.
(define %entries (make-ephemeron-eq-hashtable))

(define %serial 0)

(define (%live-entries b)
  (let ([live (filter (lambda (e) (not (buffers:anchor-deleted? (%entry-anchor e)))) (eq-hashtable-ref %entries b '()))])
    (eq-hashtable-set! %entries b live)
    live))

(define (%entry-position e) (- (buffers:anchor-position (%entry-anchor e)) 1))

(define (%entry-at b p)
  (find (lambda (e) (= (%entry-position e) p)) (%live-entries b)))

(define (%entry-node b e)
  (let ([doc (buffers:document b)] [p (%entry-position e)])
    (and (< p (document:length doc))
         (let ([t (document:token doc p)])
           (and (%chart-atom? t) t)))))

(define (%chart-buffers)
  (filter buffers:live? (vector->list (hashtable-keys %entries))))

(define (%failure? c)
  (not (or (cancelled? c) (warning-only? c))))

(define (%with-chart e proc)
  (and (not (%entry-failed? e))
       (guard (c [(%failure? c) (%entry-failed?-set! e #t) (report c) #f])
         (proc (%entry-chart e)))))

(define (%series-of chart)
  (let ([all ((%chart-series-procedure chart))])
    (unless (and (list? all) (for-all series? all))
      (assertion-violation 'charts:chart "a series procedure returned what is not a list of series" all))
    all))

(define (%labels-text labels) (format "~{~a~^ ~}" labels))

;; Expanded at each draw, so a label set that appears later, such as an
;; interface that comes up, is drawn.
(define (%expanded all)
  (apply append
    (map (lambda (s)
           (let ([labels (%series-labels s)])
             (if (list? labels)
                 (list s)
                 (map (lambda (labels)
                        (%make-series (if (string=? (%series-name s) "")
                                          (%labels-text labels)
                                          (string-append (%series-name s) " " (%labels-text labels)))
                                      (%series-metric s) labels))
                      (let ([sets (metrics:label-sets (%series-metric s))])
                        (if labels (filter labels sets) sets))))))
         all)))

(define (%limits-of chart)
  (let ([all (if (%chart-limits-procedure chart) ((%chart-limits-procedure chart)) '())])
    (unless (and (list? all) (for-all (lambda (l) (and (pair? l) (string? (car l)) (%finite? (cdr l)))) all))
      (assertion-violation 'charts:chart "a limits procedure returned what is not a list of labels and values" all))
    all))

(define-record-type %window
  (sealed #t)
  (fields seconds end))

(define %windows (make-weak-eq-hashtable))

(define (%check-view who view)
  (unless (views:view? view) (assertion-violation who "not a view" view)))

(define (%window-of view group)
  (let ([w (assoc group (eq-hashtable-ref %windows view '()))])
    (if w
        (cdr w)
        (make-%window (let ([b (views:buffer view)]) (if b (buffers:with-buffer b (window-seconds)) (window-seconds))) #f))))

(define (window view group)
  (%check-view 'charts:window view)
  (unless (string? group) (assertion-violation 'charts:window "not a group" group))
  (let ([w (%window-of view group)])
    (values (%window-seconds w) (%window-end w))))

(define (set-window! view group seconds end)
  (%check-view 'charts:set-window! view)
  (unless (string? group) (assertion-violation 'charts:set-window! "not a group" group))
  (unless (%positive? seconds) (assertion-violation 'charts:set-window! "not a positive number of seconds" seconds))
  (unless (or (not end) (%finite? end)) (assertion-violation 'charts:set-window! "not a time" end))
  (eq-hashtable-set! %windows view
    (cons (cons group (make-%window seconds end))
          (remp (lambda (w) (string=? (car w) group)) (eq-hashtable-ref %windows view '()))))
  (%follow-drawing!))

(define (%follows? view group)
  (not (%window-end (%window-of view group))))

(define %wanted (make-eq-hashtable))

(define (%live-wants)
  (let ([wants (make-eq-hashtable)])
    (define (want! source seconds)
      (hashtable-update! wants source (lambda (old) (if old (min old seconds) seconds)) #f))
    (for-each
      (lambda (b)
        (let ([seconds (buffers:with-buffer b (interval))])
          (for-each
            (lambda (v)
              (let ([ranges (views:drawn-ranges v)])
                (for-each
                  (lambda (e)
                    (let ([p (%entry-position e)] [node (%entry-node b e)])
                      (when (and node
                                 (exists (lambda (r) (and (<= (car r) p) (< p (cdr r)))) ranges)
                                 (%follows? v (%group node)))
                        (for-each
                          (lambda (s)
                            (let ([source (metrics:source (%series-metric s))])
                              (when source (want! source seconds))))
                          (or (%with-chart e %series-of) '())))))
                  (%live-entries b))))
            (views:showing b))))
      (%chart-buffers))
    wants))

;; The wants are the plugin's whoever changes what is drawn, so the last
;; atom to leave takes them back.
(define (%follow-drawing!)
  (call-as-owner %self
    (lambda ()
      (let ([wants (%live-wants)])
        (vector-for-each
          (lambda (source)
            (unless (hashtable-contains? wants source)
              (hashtable-delete! %wanted source)
              (sampler:unwant source)))
          (hashtable-keys %wanted))
        (let-values ([(sources intervals) (hashtable-entries wants)])
          (vector-for-each
            (lambda (source seconds)
              (unless (eqv? seconds (hashtable-ref %wanted source #f))
                (hashtable-set! %wanted source seconds)
                (sampler:want source seconds)))
            sources intervals))))))

(define (%drawn-ranges-changed view buffer)
  (when (pair? (eq-hashtable-ref %entries buffer '())) (%follow-drawing!)))

;; The ranges hook does not run when an edit only carries a range's ends
;; along, as when it moves or deletes an atom.
(define (%edited buffer edit)
  (when (pair? (eq-hashtable-ref %entries buffer '())) (%follow-drawing!)))

(define (%killed b)
  (when (eq-hashtable-contains? %entries b)
    (eq-hashtable-delete! %entries b)
    (%follow-drawing!)))

(define (set-chart! buffer node chart)
  (unless (buffers:buffer? buffer) (assertion-violation 'charts:set-chart! "not a buffer" buffer))
  (unless (chart? chart) (assertion-violation 'charts:set-chart! "not a chart" chart))
  (let* ([doc (buffers:document buffer)]
         [p (and (document:node? node) (document:node-start node))]
         [t (and p (< p (document:length doc)) (document:token doc p))])
    (unless (and (%chart-atom? t) (eq? (document:node-document node) doc))
      (assertion-violation 'charts:set-chart! "not a chart atom of the buffer" node))
    (cond
      [(%entry-at buffer p)
       => (lambda (e)
            (%entry-chart-set! e chart)
            (%entry-failed?-set! e #f))]
      [else
       (set! %serial (+ %serial 1))
       (eq-hashtable-set! %entries buffer
         (cons (make-%entry (buffers:anchor buffer (+ p 1)) %serial chart #f) (%live-entries buffer)))])
    (%follow-drawing!)))

(define (%unit-of all)
  (let ([units (fold-left (lambda (acc s) (let ([u (metrics:unit (%series-metric s))]) (if (memq u acc) acc (cons u acc))))
                          '() all)])
    (when (> (length units) 1)
      (assertion-violation 'charts:chart "series of one chart have different units" units))
    (and (pair? units) (car units))))

(define (%newest all)
  (fold-left (lambda (newest s)
               (let ([p (metrics:latest (%series-metric s) (%series-labels s))])
                 (if (and p (or (not newest) (> (car p) newest))) (car p) newest)))
             #f all))

(define (%series-json s from to)
  (let ([m (%series-metric s)] [labels (%series-labels s)])
    (list (cons "name" (%series-name s))
          (cons "points" (if from
                             (list->vector (map (lambda (p) (vector (car p) (cdr p))) (metrics:points m labels from to)))
                             '#()))
          (cons "breaks" (if from (list->vector (metrics:breaks m labels from to)) '#())))))

;; A following window ends at its newest point, not at the clock, so the
;; drawing changes only when a reading comes.
(define (%chart-json chart view group)
  (let*-values ([(seconds end) (window view group)]
                [(given) (%series-of chart)]
                [(unit) (%unit-of given)]
                [(all) (%expanded given)]
                [(to) (or end (%newest all))]
                [(from) (and to (- to seconds))])
    (json->string
      (list (cons "kind" (symbol->string (%chart-kind chart)))
            (cons "unit" (if unit (symbol->string unit) 'null))
            (cons "range" (let ([r (%chart-range chart)])
                            (if r (list (cons "min" (inexact (car r))) (cons "max" (inexact (cdr r)))) 'null)))
            (cons "start" (if from (inexact from) 'null))
            (cons "end" (if to (inexact to) 'null))
            (cons "limits" (list->vector (map (lambda (l) (list (cons "label" (car l)) (cons "value" (inexact (cdr l)))))
                                              (%limits-of chart))))
            (cons "series" (list->vector (map (lambda (s) (%series-json s from to)) all)))))))

;; As the page writes them, so a key and the chart's tooltip agree.
(define (%plain-text v)
  (cond
    [(integer? v) (number->string (exact v))]
    [(< (abs v) 10) (format "~,2f" v)]
    [else (format "~,1f" v)]))

(define (%bytes-text v)
  (let loop ([x (abs v)] [prefixes '("B" "KiB" "MiB" "GiB" "TiB" "PiB" "EiB")])
    (if (and (>= x 1024) (pair? (cdr prefixes)))
        (loop (/ x 1024) (cdr prefixes))
        (string-append (if (negative? v) "-" "")
                       (if (string=? (car prefixes) "B") (%plain-text x) (format "~,1f" x)) " " (car prefixes)))))

(define (%value-text unit v)
  (case unit
    [(ratio) (format "~,1f %" (* 100 v))]
    [(bytes) (%bytes-text v)]
    [(bytes-per-second) (string-append (%bytes-text v) "/s")]
    [(hertz) (if (>= (abs v) 1e9) (format "~,2f GHz" (/ v 1e9)) (format "~a MHz" (exact (round (/ v 1e6)))))]
    [(celsius) (string-append (%plain-text v) " °C")]
    [(rpm) (format "~a rpm" (exact (round v)))]
    [(watts) (string-append (%plain-text v) " W")]
    [(volts) (string-append (%plain-text v) " V")]
    [(amperes) (string-append (%plain-text v) " A")]
    [(seconds) (string-append (%plain-text v) " s")]
    [(#f) (%plain-text v)]
    [else (format "~a ~a" (%plain-text v) unit)]))

(define (series-key chart)
  (unless (chart? chart) (assertion-violation 'charts:series-key "not a chart" chart))
  (let* ([given (%series-of chart)] [unit (%unit-of given)] [all (%expanded given)])
    (haml
      (:span.charts-key
        (map (lambda (s i)
               (let ([p (metrics:latest (%series-metric s) (%series-labels s))])
                 (haml (:span.charts-key-entry
                         (:span.charts-swatch ([data-series (number->string (modulo i 8))] [aria-hidden "true"]))
                         (%series-name s) " "
                         (:span.charts-key-value (if p (%value-text unit (cdr p)) "–"))))))
             all (iota (length all)))))))

(define (%draw node view)
  (let* ([b (views:buffer view)]
         [e (and b (%entry-at b (document:node-start node)))]
         [mark (views:keymap-mark keymap)]
         [chart (and e (%with-chart e (lambda (chart) (%chart-json chart view (%group node)))))])
    (if chart
        (haml (:charts-chart.charts-atom ([id "charts-" (views:id view) "-" (%entry-serial e)] [data-keymap mark]
                                          ["chart" chart]
                                          ["connect" (views:id view) " " (%group node)])))
        (haml (:div.charts-atom ([data-keymap mark]))))))

(buffers:define-kind atom (content atom) (draw %draw) (keymap keymap))

(define %atom-kind (buffers:kind-name (buffers:constructor-kind atom)))

(define (posn-time posn)
  (let ([part (views:posn-part posn)])
    (and (list? part)
         (let ([t (assoc "time" part)])
           (and t (%finite? (cdr t)) (cdr t))))))

(define (posn-series posn)
  (let ([part (views:posn-part posn)])
    (and (list? part)
         (let ([i (assoc "series" part)])
           (and i (fixnum? (cdr i)) (fx>= (cdr i) 0) (cdr i))))))

(define (%current-view who)
  (let ([view (views:current)])
    (unless (and view (views:buffer view))
      (assertion-violation who "no view with a buffer is current"))
    view))

(define (%group-entries b group)
  (filter (lambda (e) (let ([node (%entry-node b e)]) (and node (string=? group (%group node))))) (%live-entries b)))

(define (%groups-at view)
  (let* ([b (views:buffer view)] [doc (buffers:document b)] [p (views:point view)]
         [t (and (< p (document:length doc)) (document:token doc p))])
    (if (%chart-atom? t)
        (list (%group t))
        (fold-left (lambda (groups e)
                     (let ([node (%entry-node b e)])
                       (if (and node (not (member (%group node) groups))) (append groups (list (%group node))) groups)))
                   '() (list-sort (lambda (e f) (< (%entry-position e) (%entry-position f))) (%live-entries b))))))

(define (%kept-seconds view group seconds end)
  (let* ([b (views:buffer view)]
         [all (%expanded (apply append (map (lambda (e) (or (%with-chart e %series-of) '())) (%group-entries b group))))]
         [oldest (fold-left (lambda (oldest s)
                              (let ([ps (metrics:points (%series-metric s) (%series-labels s))])
                                (if (and (pair? ps) (or (not oldest) (< (caar ps) oldest))) (caar ps) oldest)))
                            #f all)]
         [to (or end (%newest all))])
    (if (and oldest to) (max seconds (- to oldest)) seconds)))

(define (%change-windows! who change)
  (let ([view (%current-view who)])
    (for-each
      (lambda (group)
        (let-values ([(seconds end) (window view group)])
          (set-window! view group (change view group seconds end) end)))
      (%groups-at view))))

(commands:define-command (zoom-in)
  "Halves the window of the chart at point, or of every chart in the buffer with point on none, down to 10 seconds, keeping its end."
  (%change-windows! 'charts:zoom-in (lambda (view group seconds end) (if (> seconds 10) (max 10 (/ seconds 2)) seconds))))

(commands:define-command (zoom-out)
  "Doubles the window of the chart at point, or of every chart in the buffer with point on none, up to what its series keep, keeping its end."
  (%change-windows! 'charts:zoom-out
    (lambda (view group seconds end) (min (* 2 seconds) (%kept-seconds view group seconds end)))))

(commands:define-command (reset-window)
  "Gives the window of the chart at point, or of every chart in the buffer with point on none, charts:window-seconds, and makes it follow now."
  (let ([view (%current-view 'charts:reset-window)])
    (for-each (lambda (group) (set-window! view group (buffers:with-buffer (views:buffer view) (window-seconds)) #f))
              (%groups-at view))))

(commands:define-command (zoom-to-drag [event (keys:command-event)])
  "Sets the window of the chart dragged across to the times between the drag's start and end, which stops following now."
  (let* ([start (keys:event-start event)] [view (views:posn-view start)] [node (views:posn-node start)]
         [from (posn-time start)] [to (posn-time (keys:event-end event))])
    (when (and view (%chart-atom? node) from to (not (= from to)))
      (set-window! view (%group node) (abs (- to from)) (max from to)))))

(commands:define-command (follow [event (keys:command-event)])
  "Makes the window of the chart clicked follow now, keeping its length."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [node (views:posn-node posn)])
    (when (and view (%chart-atom? node))
      (set-window! view (%group node) (%window-seconds (%window-of view (%group node))) #f))))

(define (%read-metric)
  (let ([m (ask:choice "Chart metric: "
                       (map (lambda (m) (cons (symbol->string (metrics:name m)) m)) (metrics:all)))])
    (values m
            (cond
              [(null? (metrics:label-names m)) '()]
              [(null? (metrics:label-sets m)) #f]
              [else (ask:choice "Labels: "
                                (cons (cons "every label set" #f)
                                      (map (lambda (l) (cons (%labels-text l) l)) (metrics:label-sets m))))]))))

(define (%metric-buffer m)
  (let ([name (format "*Chart: ~a*" (metrics:name m))])
    (or (buffers:find name)
        (let ([b (buffers:make name "")])
          (buffers:set-silent! b #t)
          (buffers:insert! b 1 (atom '()))
          (modes:set-major-mode modes:special b)
          (buffers:set-read-only! b #t)
          b))))

(commands:define-command (show-metric [(metric labels) (%read-metric)])
  "Shows *Chart: NAME*, a chart of METRIC's series for LABELS, or of every label set when LABELS is #f, that follows its readings while drawn, and selects its view."
  (unless (metrics:metric? metric) (assertion-violation 'charts:show-metric "not a metric" metric))
  (unless (or (not labels) (list? labels)) (assertion-violation 'charts:show-metric "not a list of labels or #f" labels))
  (let* ([b (%metric-buffer metric)]
         [name (symbol->string (metrics:name metric))]
         [title (if (pair? labels) (format "~a ~a" name (%labels-text labels)) name)]
         [series-name (cond [(not labels) ""] [(null? labels) name] [else (%labels-text labels)])])
    (set-chart! b (document:token (buffers:document b) 1)
                (chart (title title) (series (lambda () (list (series series-name metric labels))))))
    (let ([view (layout:display-buffer b)])
      (layout:select! view)
      (views:set-point! view 1))))

(hooks:add! views:drawn-ranges-changed %drawn-ranges-changed)
(hooks:add! buffers:after-edit %edited)
(hooks:add! buffers:killed %killed)
(tables:set! web:stylesheets 'charts "charts/charts.css")
(tables:set! web:scripts 'charts "charts/charts.js")
(keys:bind! keymap "+" zoom-in)
(keys:bind! keymap "-" zoom-out)
(keys:bind! keymap "=" reset-window)
(keys:bind! keymap "<down-mouse-1>" keys:ignore)
(keys:bind! keymap "<double-down-mouse-1>" keys:ignore)
(keys:bind! keymap "<drag-mouse-1>" zoom-to-drag)
(keys:bind! keymap "<double-mouse-1>" follow)

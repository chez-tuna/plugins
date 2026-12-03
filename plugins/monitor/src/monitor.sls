#!tuna
(import (charts) (proced) (machine) (sensors) (metrics) (sampler) (buffers) (document) (views) (layout) (layout-split)
        (keys) (commands) (modes) (ask) (transient) (status-line) (ui) (options) (hooks) (tables) (haml) (web))

(define %self (current-owner))

(define %group "monitor")

;; The widest line a panel draws without wrapping, a mount's line, in
;; cells of the dashboard's font: a column narrower than this cannot
;; hold it.
(define %widest-line 47)

(define-record-type (%panel %make-panel panel?)
  (sealed #t)
  (fields title sources summary key-row floor-extra full-extra charts details weight span?))

(define (%optional-procedure? v) (or (not v) (procedure? v)))

(define (%make-checked-panel title sources summary key-row floor-extra full-extra charts details weight span?)
  (unless (string? title) (assertion-violation 'monitor:panel "not a string" title))
  (for-each (lambda (s) (unless (sampler:source? s) (assertion-violation 'monitor:panel "not a source" s))) sources)
  (for-each (lambda (p) (unless (%optional-procedure? p) (assertion-violation 'monitor:panel "not a procedure" p)))
            (list summary floor-extra full-extra))
  (unless (procedure? key-row) (assertion-violation 'monitor:panel "not a procedure" key-row))
  (for-each (lambda (c) (unless (charts:chart? c) (assertion-violation 'monitor:panel "not a chart" c)))
            (append charts details))
  (unless (and (real? weight) (positive? weight)) (assertion-violation 'monitor:panel "not a positive weight" weight))
  (%make-panel title sources summary key-row floor-extra full-extra charts details weight span?))

;; Each clause's expressions are bound in the order written, so they are
;; evaluated in that order whatever the constructor's argument order.
(define-syntax panel
  (lambda (x)
    (define (clause-name c)
      (syntax-case c ()
        [(k . rest) (and (identifier? #'k)
                         (memq (syntax->datum #'k)
                               '(title sources summary key-row floor-extra full-extra charts details weight span)))
         (syntax->datum #'k)]
        [_ (syntax-violation 'monitor:panel
             "not a clause: title, sources, summary, key-row, floor-extra, full-extra, charts, details, weight or span" x c)]))
    (define (clause-expressions name c)
      (syntax-case c ()
        [(_) (eq? name 'span) '()]
        [(_ e) (memq name '(title summary key-row floor-extra full-extra weight)) (list #'e)]
        [(_ e ...) (memq name '(sources charts details)) #'(e ...)]
        [_ (syntax-violation 'monitor:panel (if (eq? name 'span) "expected (span)" (format "expected (~a expression)" name)) x c)]))
    (syntax-case x ()
      [(_ clause ...)
       (let* ([clauses #'(clause ...)]
              [names (map clause-name clauses)]
              [expressions (map clause-expressions names clauses)]
              [temps (map generate-temporaries expressions)])
         (let check ([cs clauses] [ns names])
           (unless (null? cs)
             (when (memq (car ns) (cdr ns)) (syntax-violation 'monitor:panel "a clause given twice" x (car cs)))
             (check (cdr cs) (cdr ns))))
         (unless (memq 'title names) (syntax-violation 'monitor:panel "a panel needs a title clause" x))
         (unless (memq 'key-row names) (syntax-violation 'monitor:panel "a panel needs a key-row clause" x))
         (let ([temps-of (lambda (name)
                           (let ([found (memq name names)])
                             (if found (list-ref temps (- (length names) (length found))) '())))])
           (define (one name default) (let ([ts (temps-of name)]) (if (null? ts) default (car ts))))
           (with-syntax ([((t e) ...) (apply append (map (lambda (ts es) (map list ts es)) temps expressions))]
                         [title (one 'title #f)]
                         [(source ...) (temps-of 'sources)]
                         [summary (one 'summary #'#f)]
                         [key-row (one 'key-row #f)]
                         [floor-extra (one 'floor-extra #'#f)]
                         [full-extra (one 'full-extra #'#f)]
                         [(chart ...) (temps-of 'charts)]
                         [(detail ...) (temps-of 'details)]
                         [weight (one 'weight #'20)]
                         [span? (if (memq 'span names) #'#t #'#f)])
             #'(let* ([t e] ...)
                 (%make-checked-panel title (list source ...) summary key-row floor-extra full-extra (list chart ...)
                                      (list detail ...) weight span?)))))]
      [_ (syntax-violation 'monitor:panel "expected (monitor:panel clause ...)" x)])))

;; A panel's floor: its title, its key row, what its floor tier adds, the
;; least of each chart that holds two axis labels and a line, and its
;; padding, in lines of the dashboard's font.
(define (%extra p which columns)
  (let ([proc (which p)])
    (and proc (let ([e (proc columns)])
                (unless (or (not e) (and (pair? e) (fixnum? (car e)) (fx>= (car e) 0) (html? (cdr e))))
                  (assertion-violation 'monitor:panel "an extra returned what is neither (lines . html) nor #f" e))
                e))))

(define (%extra-lines p which columns)
  (let ([e (%extra p which columns)]) (if e (car e) 0)))

(define (%floor-lines p columns)
  (+ 3 (* 3 (max 1 (length (%panel-charts p)))) (%extra-lines p %panel-floor-extra columns)))

(define (%full-lines p columns) (%extra-lines p %panel-full-extra columns))

(define (%height placed k)
  (let loop ([placed placed] [group '()] [lines 0] [rows 0])
    (define (flushed) (if (null? group) (values lines rows) (values (+ lines (apply max group)) (+ rows 1))))
    (cond
      [(null? placed) (let-values ([(lines rows) (flushed)]) (+ lines (* 1/2 (max 0 (- rows 1)))))]
      [(%panel-span? (caar placed))
       (let-values ([(lines rows) (flushed)]) (loop (cdr placed) '() (+ lines (cadar placed)) (+ rows 1)))]
      [(= (+ 1 (length group)) k)
       (let-values ([(lines rows) (values (+ lines (apply max (cadar placed) group)) (+ rows 1))])
         (loop (cdr placed) '() lines rows))]
      [else (loop (cdr placed) (cons (cadar placed) group) lines rows)])))

(define (fit shown columns rows phone?)
  (unless (and (list? shown) (for-all panel? shown)) (assertion-violation 'monitor:fit "not a list of panels" shown))
  (unless (and (fixnum? columns) (fx>= columns 0)) (assertion-violation 'monitor:fit "not a count of columns" columns))
  (unless (and (fixnum? rows) (fx>= rows 0)) (assertion-violation 'monitor:fit "not a count of rows" rows))
  (if phone?
      ;; Alone in a narrow view, rows wrap rather than drop, so every panel
      ;; takes its full tier whatever its width.
      (let ([width (max columns %widest-line)])
        (values 1 (map (lambda (p) (let ([full (%full-lines p width)])
                                     (list p (+ (%floor-lines p width) full) (> full 0))))
                       shown)))
      (let* ([k (max 1 (quotient columns %widest-line))] [width (quotient columns k)])
        (let take ([ps shown] [placed '()])
          (let ([next (and (pair? ps) (append placed (list (list (car ps) (%floor-lines (car ps) width) #f))))])
            (if (and next (or (null? placed) (<= (%height next k) rows)))
                (take (cdr ps) next)
                (values k
                  (let upgrade ([before '()] [after placed])
                    (if (null? after)
                        (reverse before)
                        (let* ([entry (car after)] [full (%full-lines (car entry) width)]
                               [better (list (car entry) (+ (cadr entry) full) #t)]
                               [tried (append (reverse before) (list better) (cdr after))])
                          (if (and (> full 0) (<= (%height tried k) rows))
                              (upgrade (cons better before) (cdr after))
                              (upgrade (cons entry before) (cdr after)))))))))))))

(define (%positive? v) (and (real? v) (finite? v) (positive? v)))

(define (%interval-changed seconds) (%follow-drawing!))

(options:define-option interval 2 %positive?
  "Seconds between readings of the sources the drawn panels read while *Monitor* is drawn." %interval-changed)

(options:define-option cpu-temperature-chips '("k10temp" "coretemp" "zenpower" "cpu_thermal")
  (lambda (v) (and (list? v) (for-all string? v)))
  "Hardware monitor chips whose temperatures the CPU panel shows, by chip name.")

(options:define-option show-container-interfaces? #f boolean?
  "Whether the network panel shows Docker's interfaces: veth, br- and docker0.")

;; A limit drawn far from every reading looks like an alarm, so it stays
;; a figure until a reading comes this close.
(options:define-option limit-margin 10 %positive?
  "How near, in degrees, a temperature comes to its sensor's limit before the chart draws the limit as a line.")

(hooks:define-hook mode-hook "Called in each buffer that turns on monitor:mode.")

(tables:define-table keymap "Keys in *Monitor*.")

(tables:define-table %title-keys)

(tables:define-table processes-keymap "Keys of monitor:processes-mode, in the monitor's process list.")

(modes:define-major-mode mode (parent modes:special) (lighter "Monitor") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define (%latest m labels)
  (let ([p (metrics:latest m labels)])
    (and p (cdr p))))

(define (%percent share) (exact (round (* 100 share))))

(define (%bytes-text bytes)
  (let loop ([size (inexact bytes)] [prefixes '("" "Ki" "Mi" "Gi" "Ti" "Pi" "Ei")])
    (if (and (>= size 1024.0) (pair? (cdr prefixes)))
        (loop (/ size 1024.0) (cdr prefixes))
        (if (< size 10)
            (format "~,1f ~aB" size (car prefixes))
            (format "~a ~aB" (exact (round size)) (car prefixes))))))

(define (%rate-text bytes) (string-append (%bytes-text bytes) "/s"))

(define (%celsius-text c) (format "~,1f °C" c))

(define (%labels-text labels) (format "~{~a~^ ~}" labels))

(define (%meter label share)
  (let ([share (max 0 (min 1 share))])
    (haml (:meter.monitor-meter ([min "0"] [max "1"] [value (number->string (inexact share))] [aria-label label])
            (%percent share) "%"))))

(define (%key-entry name value)
  (haml (:span.monitor-key-entry name " " (:span.monitor-key-value value))))

(define (%key-row . entries)
  (haml (:div.monitor-key-row entries)))

(define (%mean xs) (and (pair? xs) (/ (apply + xs) (length xs))))

(define (%latest-values m)
  (filter values (map (lambda (labels) (%latest m labels)) (metrics:label-sets m))))

(define (%hottest labels-ok?)
  (fold-left (lambda (best labels)
               (let ([c (%latest sensors:temperature labels)])
                 (if (and c (labels-ok? labels) (or (not best) (> c (cdr best)))) (cons labels c) best)))
             #f (metrics:label-sets sensors:temperature)))

(define (%cpu-chip? labels) (and (member (car labels) (cpu-temperature-chips)) #t))

(define (%joined parts) (format "~{~a~^ · ~}" (filter values parts)))

;; The compact chart draws the modes its key row names; the expanded
;; panel draws every core.
(define %cpu-chart
  (charts:chart
    (title "Busy by mode")
    (kind stacked-area)
    (range 0 1)
    (series (lambda () (list (charts:series "user" machine:cpu-mode-share '(user))
                             (charts:series "system" machine:cpu-mode-share '(system))
                             (charts:series "iowait" machine:cpu-mode-share '(iowait)))))))

(define (%cpu-summary)
  (let ([frequency (%mean (%latest-values machine:cpu-frequency))] [hottest (%hottest %cpu-chip?)]
        [loads (map (lambda (m) (%latest m '())) (list machine:load-average-1 machine:load-average-5 machine:load-average-15))])
    (%joined (list (and frequency (format "~,1f GHz" (/ frequency 1e9)))
                   (and hottest (format "~a °C" (exact (round (cdr hottest)))))
                   (and (for-all values loads) (format "load ~{~,2f~^ ~}" loads))))))

(define (%cpu-key-row)
  (let ([usage (%latest machine:cpu-usage '())])
    (%key-row (%key-entry "busy" (if usage (format "~a%" (%percent usage)) "–")) (charts:series-key %cpu-chart))))

(define (%cpu-cores columns)
  (cons 2
        (haml (:div.monitor-cores
                (map (lambda (labels)
                       (let ([share (%latest machine:cpu-core-usage labels)])
                         (haml (:span.monitor-core (:span.monitor-core-name "C" (%labels-text labels))
                                 (%meter (string-append "CPU " (%labels-text labels)) (or share 0))
                                 (:span.monitor-core-value (if share (format "~a%" (%percent share)) "–"))))))
                     (metrics:label-sets machine:cpu-core-usage))))))

(define cpu-panel
  (panel
    (title "CPU")
    (sources machine:cpu machine:cpufreq machine:load sensors:hwmon)
    (summary %cpu-summary)
    (key-row %cpu-key-row)
    (floor-extra %cpu-cores)
    (charts %cpu-chart)
    (details (charts:chart
               (title "Busy by core")
               (range 0 1)
               (series (lambda () (list (charts:series "CPU" machine:cpu-core-usage #f))))))
    (weight 32)
    (span)))

(define %memory-chart
  (charts:chart
    (title "Used and available")
    (kind stacked-area)
    (series (lambda () (list (charts:series "used" machine:memory-used '())
                             (charts:series "available" machine:memory-available '()))))))

(define (%memory-summary)
  (let ([total (%latest machine:memory-total '())] [used (%latest machine:memory-used '())])
    (and total used (format "~a of ~a" (%bytes-text used) (%bytes-text total)))))

;; Swap comes first, so a narrow column drops the figures the chart
;; already shows before it.
(define (%memory-figures columns)
  (let ([swap-total (%latest machine:swap-total '())] [swap-used (%latest machine:swap-used '())])
    (cons 1
          (%key-row
            (if (and swap-total swap-used (> swap-total 0))
                (%key-entry "swap" (format "~a of ~a" (%bytes-text swap-used) (%bytes-text swap-total)))
                "")
            (map (lambda (name m)
                   (let ([v (%latest m '())]) (if v (%key-entry name (%bytes-text v)) "")))
                 '("total" "cached" "free")
                 (list machine:memory-total machine:memory-cached machine:memory-free))))))

(define memory-panel
  (panel
    (title "Memory")
    (sources machine:memory)
    (summary %memory-summary)
    (key-row (lambda () (%key-row (charts:series-key %memory-chart))))
    (full-extra %memory-figures)
    (charts %memory-chart)
    (weight 40)))

(define (%pressure-key-row)
  (%key-row (charts:series-key %pressure-chart)))

(define %pressure-chart
  (charts:chart
    (title "Some tasks stalled")
    (range 0 1)
    (series (lambda () (list (charts:series "cpu" machine:cpu-pressure-some '())
                             (charts:series "memory" machine:memory-pressure-some '())
                             (charts:series "io" machine:io-pressure-some '()))))))

(define pressure-panel
  (panel
    (title "Pressure")
    (sources machine:pressure)
    (summary (lambda () "share of time some tasks stalled"))
    (key-row %pressure-key-row)
    (charts %pressure-chart)
    (weight 20)))

(define (%file-system-fill labels)
  (let ([size (%latest machine:file-system-size labels)] [free (%latest machine:file-system-free labels)]
        [available (%latest machine:file-system-available labels)])
    (and size free available (> (+ (- size free) available) 0)
         (list (/ (- size free) (+ (- size free) available)) (- size free) (+ (- size free) available)))))

(define (%mounts)
  (filter cdr (map (lambda (labels) (cons (car labels) (%file-system-fill labels)))
                   (metrics:label-sets machine:file-system-size))))

;; A partition's reads and writes are its disk's too, so the compact chart
;; draws whole disks: nvme0n1 and sda, not nvme0n1p1 and sda1.
(define (%whole-disk? labels)
  (let* ([name (car labels)] [n (string-length name)]
         [digits (let loop ([i n]) (if (and (> i 0) (char-numeric? (string-ref name (- i 1)))) (loop (- i 1)) i))])
    (not (and (< digits n)
              (or (and (> digits 1) (char=? (string-ref name (- digits 1)) #\p) (char-numeric? (string-ref name (- digits 2))))
                  (and (> digits 1) (member (substring name 0 2) '("sd" "vd" "hd"))))))))

(define %disks-chart
  (charts:chart
    (title "Read and written")
    (series (lambda () (list (charts:series "read" machine:disk-read %whole-disk?)
                             (charts:series "written" machine:disk-write %whole-disk?))))))

(define (%disks-summary)
  (let ([n (length (%mounts))])
    (and (> n 0) (format "~a mount~a" n (if (= n 1) "" "s")))))

(define (%mount-lines columns)
  (let ([mounts (%mounts)])
    (and (>= columns %widest-line) (pair? mounts)
         (cons (length mounts)
               (haml (:div.monitor-mounts
                       (map (lambda (m)
                              (let ([share (cadr m)])
                                (haml (:div.monitor-mount
                                        (:span.monitor-mount-name (car m))
                                        (%meter (car m) share)
                                        (:span.monitor-key-value (format "~a%" (%percent share)))
                                        (:span.monitor-key-value (format "~a of ~a" (%bytes-text (caddr m)) (%bytes-text (cadddr m))))))))
                            mounts)))))))

(define disks-panel
  (panel
    (title "Disks")
    (sources machine:disks machine:file-systems)
    (summary %disks-summary)
    (key-row (lambda () (%key-row (charts:series-key %disks-chart))))
    (full-extra %mount-lines)
    (charts %disks-chart)
    (details (charts:chart
               (title "Busy")
               (range 0 1)
               (series (lambda () (list (charts:series "" machine:disk-busy #f))))))
    (weight 40)))

(define (%container-interface? name)
  (define (starts? prefix)
    (and (>= (string-length name) (string-length prefix)) (string=? prefix (substring name 0 (string-length prefix)))))
  (or (starts? "veth") (starts? "br-") (string=? name "docker0")))

(define (%shown-interface? labels)
  (or (show-container-interfaces?) (not (%container-interface? (car labels)))))

(define (%interfaces)
  (filter (lambda (labels) (and (%shown-interface? labels) (not (equal? labels '("lo")))))
          (metrics:label-sets machine:network-receive)))

(define (%traffic labels)
  (+ (or (%latest machine:network-receive labels) 0) (or (%latest machine:network-transmit labels) 0)))

;; The interface that carries the most traffic now is the one the compact
;; panel charts and names.
(define (%busiest-interface)
  (fold-left (lambda (best labels) (if (or (not best) (> (%traffic labels) (%traffic best))) labels best))
             #f (%interfaces)))

(define %network-chart
  (charts:chart
    (title "Received and sent")
    (series (lambda () (let ([i (%busiest-interface)])
                         (if i
                             (list (charts:series "▼" machine:network-receive i) (charts:series "▲" machine:network-transmit i))
                             '()))))))

(define (%network-summary)
  (let ([i (%busiest-interface)] [n (length (%interfaces))])
    (and i (format "~a · ~a interface~a" (car i) n (if (= n 1) "" "s")))))

(define (%network-totals columns)
  (let ([all (%interfaces)])
    (and (pair? all)
         (cons 1
               (%key-row (%key-entry "all ▼" (%rate-text (apply + (map (lambda (l) (or (%latest machine:network-receive l) 0)) all))))
                         (%key-entry "▲" (%rate-text (apply + (map (lambda (l) (or (%latest machine:network-transmit l) 0)) all)))))))))

(define network-panel
  (panel
    (title "Network")
    (sources machine:network)
    (summary %network-summary)
    (key-row (lambda () (%key-row (charts:series-key %network-chart))))
    (full-extra %network-totals)
    (charts %network-chart)
    (details (charts:chart
               (title "Every interface")
               (series (lambda () (list (charts:series "▼" machine:network-receive %shown-interface?)
                                        (charts:series "▲" machine:network-transmit %shown-interface?))))))
    (weight 28)))

(define (%sensor-name labels) (format "~a ~a" (car labels) (caddr labels)))

;; A sensor's warning point is its max where that is below its critical
;; point, else its critical point.
(define (%limit-of labels)
  (let ([high (%latest sensors:temperature-max labels)] [critical (%latest sensors:temperature-crit labels)])
    (cond
      [(and high critical) (min high critical)]
      [else (or high critical)])))

(define (%temperature-series)
  (let ([cpu (%hottest %cpu-chip?)] [other (%hottest (lambda (labels) (not (%cpu-chip? labels))))])
    (filter values (list (and cpu (cons "CPU" (car cpu))) (and other (cons (car (car other)) (car other)))))))

(define (%near-limits)
  (filter values
    (map (lambda (s)
           (let ([limit (%limit-of (cdr s))] [now (%latest sensors:temperature (cdr s))])
             (and limit now (>= now (- limit (limit-margin))) (cons (format "warn ~a" (%celsius-text limit)) limit))))
         (%temperature-series))))

(define %temperatures-chart
  (charts:chart
    (title "Temperatures")
    (series (lambda () (map (lambda (s) (charts:series (car s) sensors:temperature (cdr s))) (%temperature-series))))
    (limits %near-limits)))

(define (%far-limits)
  (filter values
    (map (lambda (s)
           (let ([limit (%limit-of (cdr s))] [now (%latest sensors:temperature (cdr s))])
             (and limit (not (and now (>= now (- limit (limit-margin)))))
                  (haml (:span.monitor-key-entry.monitor-limit "warn " (%celsius-text limit))))))
         (%temperature-series))))

(define temperatures-panel
  (panel
    (title "Temperatures")
    (sources sensors:hwmon)
    (summary (lambda () (let ([h (%hottest (lambda (labels) #t))]) (and h (format "hottest ~a °C" (exact (round (cdr h))))))))
    (key-row (lambda () (%key-row (charts:series-key %temperatures-chart) (%far-limits))))
    (charts %temperatures-chart)
    (details (charts:chart
               (title "Every sensor")
               (series (lambda () (list (charts:series "" sensors:temperature #f))))))
    (weight 20)))

;; A source is read only while its panel is drawn, so a panel whose
;; source has not been read yet is drawn until a reading shows it has
;; nothing, as a desktop's battery.
(define (%may-have-data? source m)
  (or (pair? (metrics:label-sets m)) (not (sampler:last-time source))))

(define %gpu-chart
  (charts:chart
    (title "Busy")
    (range 0 1)
    (series (lambda () (list (charts:series "" machine:gpu-busy #f))))))

(define gpu-panel
  (panel
    (title "GPU")
    (sources machine:gpu)
    (key-row (lambda () (and (%may-have-data? machine:gpu machine:gpu-busy) (%key-row (charts:series-key %gpu-chart)))))
    (charts %gpu-chart)
    (details (charts:chart
               (title "Memory in use")
               (series (lambda () (list (charts:series "" machine:gpu-memory-used #f))))))
    (weight 20)))

(define (%time-left-text seconds)
  (let ([minutes (exact (round (/ seconds 60)))])
    (format "~a:~2,'0d" (quotient minutes 60) (remainder minutes 60))))

(define %battery-chart
  (charts:chart
    (title "Charge")
    (range 0 1)
    (series (lambda () (list (charts:series "" sensors:battery-charge #f))))))

(define (%battery-summary)
  (let ([labels (metrics:label-sets sensors:battery-charge)])
    (and (pair? labels)
         (let ([plugged (%latest sensors:battery-plugged (car labels))] [left (%latest sensors:battery-seconds-left (car labels))])
           (%joined (list (and plugged (if (> plugged 0) "plugged in" "on battery"))
                          (and left (not (and plugged (> plugged 0))) (format "~a left" (%time-left-text left)))))))))

(define battery-panel
  (panel
    (title "Battery")
    (sources sensors:batteries)
    (summary %battery-summary)
    (key-row (lambda () (and (%may-have-data? sensors:batteries sensors:battery-charge) (%key-row (charts:series-key %battery-chart)))))
    (charts %battery-chart)
    (weight 20)))

(define (%panels-changed value)
  (for-each %build! (%dashboards-live)))

(options:define-option panels
  (list cpu-panel memory-panel network-panel disks-panel temperatures-panel pressure-panel gpu-panel battery-panel)
  (lambda (v) (and (list? v) (for-all panel? v)))
  "The panels *Monitor* shows, in priority order: those that do not fit the view are left out from the last." %panels-changed)

(options:define-option presets
  (list (list cpu-panel memory-panel network-panel disks-panel temperatures-panel pressure-panel gpu-panel battery-panel)
        (list cpu-panel memory-panel network-panel)
        (list cpu-panel disks-panel temperatures-panel pressure-panel))
  (lambda (v) (and (list? v) (pair? v) (for-all (lambda (l) (and (list? l) (for-all panel? l))) v)))
  "Lists of panels that monitor:next-preset shows in turn.")

;; The digits toggle these, as btop's 1 to 5 its boxes; 4 is the process
;; list beside the dashboard.
(define %digit-panels
  (list (cons 1 cpu-panel) (cons 2 memory-panel) (cons 3 network-panel) (cons 5 gpu-panel) (cons 6 disks-panel)
        (cons 7 temperatures-panel) (cons 8 pressure-panel)))

;; A dashboard's panels are those of monitor:panels when it was built, so
;; its nodes' indexes name them until the option changes and it is built
;; again; the panels the user hid and the preset shown are its own.
(define-record-type %state
  (sealed #t)
  (fields (mutable panels) (mutable hidden) (mutable preset)))

(define %dashboards (make-weak-eq-hashtable))

(define (%dashboard-of b) (and (buffers:buffer? b) (eq-hashtable-ref %dashboards b #f)))

(define (%dashboard? b)
  (and (buffers:buffer? b) (buffers:live? b) (eq? (modes:major-mode b) mode) (eq-hashtable-contains? %dashboards b)))

(define (%dashboards-live) (filter %dashboard? (buffers:all)))

(define (%panel-at b index)
  (let ([d (%dashboard-of b)])
    (and d (fixnum? index) (fx< -1 index (vector-length (%state-panels d))) (vector-ref (%state-panels d) index))))

(define (%node-panel view node)
  (%panel-at (views:buffer view) (document:node-attribute node 'index #f)))

(define (%failure? c)
  (not (or (cancelled? c) (warning-only? c))))

;; A procedure of a panel that raised would raise at every screen, so it
;; is reported once and the panel is left out until the panels are set
;; again.
(define %failed (make-weak-eq-hashtable))

(define (%guarded p thunk)
  (and (not (eq-hashtable-contains? %failed p))
       (guard (c [(%failure? c) (eq-hashtable-set! %failed p #t) (report c) #f])
         (thunk))))

(define (%key-row-of p)
  (%guarded p (lambda ()
                (let ([row ((%panel-key-row p))])
                  (unless (or (not row) (html? row))
                    (assertion-violation 'monitor:panel "a key row returned what is neither (haml) nor #f" row))
                  row))))

;; Per view: whether it shows the dashboard alone, as on a phone, and
;; whether it is paused.
(define %phones (make-weak-eq-hashtable))
(define %paused (make-weak-eq-hashtable))

(define (%expanded-node view b)
  (let ([doc (buffers:document b)])
    (find (lambda (p) (views:node-state view (document:token doc p) #f)) (%positions-of doc %panel-kind))))

(define (%shown-panels b)
  (let ([d (%dashboard-of b)])
    (if d
        (filter (lambda (p) (and (not (memq p (%state-hidden d))) (%key-row-of p)))
                (vector->list (%state-panels d)))
        '())))

;; The fit is read from the size of the dashboard's own cells on the
;; client that leads the view, and every client is sent its result.
(define (%fit-of view)
  (let* ([b (views:buffer view)] [shown (%shown-panels b)] [phone? (and (eq-hashtable-ref %phones view #f) #t)]
         [expanded (%expanded-node view b)] [client (views:leading-client view)])
    (let-values ([(columns rows) (if client (views:body-size view client) (values #f #f))])
      (cond
        [(and expanded (%node-panel view (document:token (buffers:document b) expanded)))
         => (lambda (p) (values 1 (list (list p (+ (%floor-lines p (or columns 0)) (%full-lines p (or columns 0))) #t)) phone?))]
        [else
         (let-values ([(k placed) (fit shown (or columns 0) (or rows 0) phone?)])
           (values k placed phone?))]))))

(define (%placed-panels view)
  (let-values ([(k placed phone?) (%fit-of view)]) (map car placed)))

(define (%grid-shown node view)
  (let ([shown (%placed-panels view)] [acc '()])
    (document:for-each-child node (+ 1 (document:node-start node)) (- (document:node-end node) 1)
      (lambda (child at)
        (when (and (document:node? child) (memq (%node-panel view child) shown))
          (set! acc (cons child acc)))))
    (reverse acc)))

(define (%lcm-to k) (fold-left lcm 1 (map (lambda (i) (+ i 1)) (iota k))))

(define (%grid-style k placed)
  (let loop ([placed placed] [group '()] [rows '()])
    (define (row-of entries)
      (format "minmax(calc(~a * var(--monitor-line)), ~afr)" (apply max (map cadr entries))
              (apply max (map (lambda (e) (%panel-weight (car e))) entries))))
    (cond
      [(null? placed)
       (let ([rows (reverse (if (null? group) rows (cons (row-of (reverse group)) rows)))])
         (format "--monitor-columns: ~a; --monitor-rows: ~{~a~^ ~}" (%lcm-to k) rows))]
      [(%panel-span? (caar placed))
       (loop (cdr placed) '() (cons (row-of (list (car placed))) (if (null? group) rows (cons (row-of (reverse group)) rows))))]
      [(= (+ 1 (length group)) k) (loop (cdr placed) '() (cons (row-of (reverse (cons (car placed) group))) rows))]
      [else (loop (cdr placed) (cons (car placed) group) rows)])))

;; The last row's panels share the grid's width, so no cell is empty.
(define (%spans k placed)
  (let* ([columns (%lcm-to k)]
         [last-row (let loop ([placed placed] [row '()])
                     (cond
                       [(null? placed) (reverse row)]
                       [(%panel-span? (caar placed)) (loop (cdr placed) '())]
                       [(= (+ 1 (length row)) k) (loop (cdr placed) '())]
                       [else (loop (cdr placed) (cons (caar placed) row))]))])
    (map (lambda (e)
           (cons (car e)
                 (cond
                   [(%panel-span? (car e)) columns]
                   [(memq (car e) last-row) (quotient columns (length last-row))]
                   [else (quotient columns k)])))
         placed)))

(define %drawn-fit (make-thread-parameter #f))

(define (%draw-grid node view)
  (let-values ([(k placed phone?) (%fit-of view)])
    (parameterize ([%drawn-fit (list placed (%spans k placed) (%fit-width view k))])
      (haml (:div.monitor-grid ([data-body-cells] [data-phone phone?] [style (and (not phone?) (%grid-style k placed))])
              (views:draw-children view node))))))

(define (%expanded? view panel-node) (and (views:node-state view panel-node #f) #t))

(define (%placed-entry p) (let ([f (%drawn-fit)]) (and f (assq p (car f)))))

(define (%fit-width view k)
  (let-values ([(columns rows) (let ([c (views:leading-client view)]) (if c (views:body-size view c) (values #f #f)))])
    (quotient (or columns 0) k)))

(define (%draw-panel node view)
  (let* ([p (%node-panel view node)] [f (%drawn-fit)] [span (and f p (assq p (cadr f)))])
    (haml (:section.monitor-panel ([data-expanded (%expanded? view node)] [style (and span (format "--monitor-span: ~a" (cdr span)))])
            (views:draw-children view node)))))

(define (%enclosing view node)
  (document:enclosing (buffers:document (views:buffer view)) (document:node-start node)))

(define (%draw-title node view)
  (let* ([p (%node-panel view node)] [summary (and p (%panel-summary p) (%guarded p (%panel-summary p)))])
    (haml (:h2.monitor-panel-title
            (:button.monitor-panel-toggle ([type "button"] [tabindex "-1"]
                                           [aria-expanded (if (%expanded? view (%enclosing view node)) "true" "false")])
              (if p (%panel-title p) ""))
            (when (string? summary) (haml (:span.monitor-panel-summary summary)))))))

(define (%draw-key-row node view)
  (let ([p (%node-panel view node)])
    (or (and p (%key-row-of p)) (haml (:div.monitor-key-row)))))

(define (%draw-extra node view)
  (let* ([p (%node-panel view node)] [entry (and p (%placed-entry p))] [f (%drawn-fit)] [columns (if f (caddr f) 0)])
    (haml (:div.monitor-extra
            (let ([e (and p (%guarded p (lambda () (%extra p %panel-floor-extra columns))))]) (if e (cdr e) ""))
            (let ([e (and entry (caddr entry) (%guarded p (lambda () (%extra p %panel-full-extra columns))))]) (if e (cdr e) ""))))))

(define (%draw-details node view)
  (if (%expanded? view (%enclosing view node))
      (haml (:div.monitor-details (views:draw-children view node)))
      (haml (:div.monitor-details ([hidden])))))

(buffers:define-kind grid (content nodes) (whole) (shown %grid-shown) (draw %draw-grid))

(buffers:define-kind %panel-node (content nodes) (draw %draw-panel))

(buffers:define-kind %title (content atom) (keymap %title-keys) (draw %draw-title))

(buffers:define-kind %key-row-node (content atom) (stops none) (draw %draw-key-row))

(buffers:define-kind %extra-node (content atom) (stops none) (draw %draw-extra))

;; The charts drawn only while their panel is expanded are no stops, so
;; point never rests where nothing is drawn.
(buffers:define-kind %details (content nodes) (stops none) (draw %draw-details))

(define (%kind-name constructor) (buffers:kind-name (buffers:constructor-kind constructor)))

(define %panel-kind (%kind-name %panel-node))

(define %title-kind (%kind-name %title))

(define %chart-kind (%kind-name charts:atom))

(define (%chart-atom) (charts:atom (list (cons 'group %group))))

;; Each detail chart is named by a key of its series under it, as a
;; legend would.
(define (%draw-detail-chart node view)
  (let* ([b (views:buffer view)] [panel (%node-panel view (%enclosing view (%enclosing view node)))]
         [i (document:node-attribute node 'chart 0)]
         [chart (and panel (< i (length (%panel-details panel))) (list-ref (%panel-details panel) i))])
    (haml (:div.monitor-detail-chart (views:draw-children view node) (if chart (charts:series-key chart) "")))))

(buffers:define-kind %detail-chart (content nodes) (draw %draw-detail-chart))

(define (%datum panels)
  (apply grid '()
    (map (lambda (p i)
           (let ([index (list (cons 'index i))])
             (apply %panel-node index
               (append (list (%title index) (%key-row-node index) (%extra-node index))
                       (map (lambda (c) (%chart-atom)) (%panel-charts p))
                       (if (null? (%panel-details p))
                           '()
                           (list (apply %details index
                                        (map (lambda (c j) (%detail-chart (list (cons 'chart j)) (%chart-atom)))
                                             (%panel-details p) (iota (length (%panel-details p)))))))))))
         panels (iota (length panels)))))

(define (%positions-of doc kind)
  (filter (lambda (p) (let ([t (document:token doc p)]) (and (document:node? t) (eq? (document:node-kind t) kind))))
          (iota (document:length doc))))

(define (%build! b)
  (let ([panels (panels)] [d (%dashboard-of b)])
    (if d
        (%state-panels-set! d (list->vector panels))
        (eq-hashtable-set! %dashboards b (make-%state (list->vector panels) '() 0)))
    (for-each (lambda (p) (eq-hashtable-delete! %failed p)) panels)
    (buffers:with-read-only-inhibited b
      (buffers:splice! b 0 (document:length (buffers:document b)) (document:from-datum (%datum panels))))
    (let ([doc (buffers:document b)])
      (for-each (lambda (position chart) (charts:set-chart! b (document:token doc position) chart))
                (%positions-of doc %chart-kind)
                (apply append (map (lambda (p) (append (%panel-charts p) (%panel-details p))) panels))))
    (%follow-drawing!)))

(define (%distinct items)
  (fold-left (lambda (acc x) (if (memq x acc) acc (append acc (list x)))) '() items))

(define (%drawn-views b)
  (filter (lambda (v) (pair? (views:drawn-ranges v))) (views:showing b)))

;; Only the panels a view draws are read, so a panel the fit leaves out
;; costs nothing; a paused view reads nothing.
(define (%view-sources view)
  (if (eq-hashtable-ref %paused view #f)
      '()
      (%distinct (apply append (map %panel-sources (%placed-panels view))))))

(define %wanted (make-eq-hashtable))

;; The wants are the plugin's whoever changes what is drawn, so the last
;; dashboard hidden takes them back.
(define (%follow-drawing!)
  (call-as-owner %self
    (lambda ()
      (let ([wants (make-eq-hashtable)])
        (for-each
          (lambda (b)
            (let ([seconds (buffers:with-buffer b (interval))])
              (for-each
                (lambda (v)
                  (for-each (lambda (s) (hashtable-update! wants s (lambda (old) (if old (min old seconds) seconds)) #f))
                            (%view-sources v)))
                (%drawn-views b))))
          (%dashboards-live))
        (vector-for-each
          (lambda (s)
            (unless (hashtable-contains? wants s)
              (hashtable-delete! %wanted s)
              (sampler:unwant s)))
          (hashtable-keys %wanted))
        (let-values ([(sources intervals) (hashtable-entries wants)])
          (vector-for-each
            (lambda (s seconds)
              (unless (eqv? seconds (hashtable-ref %wanted s #f))
                (hashtable-set! %wanted s seconds)
                (sampler:want s seconds)))
            sources intervals))))))

(define (%drawn-ranges-changed view buffer)
  (when (%dashboard? buffer) (%follow-drawing!)))

(define (%killed b)
  (when (eq-hashtable-contains? %dashboards b)
    (eq-hashtable-delete! %dashboards b)
    (%follow-drawing!)))

(define (%dashboard-buffer) (find %dashboard? (buffers:all)))

(define (%current-view who)
  (let ([view (views:current)])
    (unless (and view (%dashboard? (views:buffer view)))
      (assertion-violation who "not in *Monitor*"))
    view))

(commands:define-command (refresh)
  "Reads every source the drawn panels read at once; the charts' sources follow their charts."
  (for-each (lambda (s) (when (sampler:interval s) (sampler:read-now! s)))
            (%view-sources (%current-view 'monitor:refresh))))

(define (%set-up)
  (options:set-local! buffers:revert-function refresh))

(define (%make-dashboard!)
  (let ([b (buffers:make "*Monitor*" (grid '()))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    (%build! b)
    b))

;;; The arrangement: the dashboard, and beside it the monitor's own list.

(define %list-name "*Monitor processes*")

(define (%list-buffer) (let ([b (buffers:find %list-name)]) (and b (buffers:live? b) b)))

(define (%monitor-list? b) (and b (eq? b (%list-buffer))))

(modes:define-minor-mode processes-mode
  "Whether the buffer is the monitor's process list, where the dashboard's panel keys work too."
  (state () (%monitor-list? (buffers:current)))
  (keymap processes-keymap))

;; A list at least this wide shows the user and memory columns too.
(define %wide-list 70)

(define (%compact-format view)
  (let-values ([(columns rows) (let ([c (views:leading-client view)]) (if c (views:body-size view c) (values #f #f)))])
    (if (and columns (< columns %wide-list))
        (list proced:pid proced:cpu proced:rss proced:args)
        (list proced:pid proced:user proced:thcount proced:cpu proced:memory proced:rss proced:args))))

;; The list's columns follow its view's width, from the next reading.
(define (%list-updated b)
  (when (%monitor-list? b)
    (let ([view (find layout:view-node (views:showing b))])
      (when view
        (let ([chosen (%compact-format view)])
          (unless (equal? chosen (buffers:with-buffer b (proced:format)))
            (call-as-owner %self (lambda () (buffers:with-buffer b (options:set-local! proced:format chosen))))))))))

(define (%make-list!)
  (let ([b (proced:make-list %list-name)])
    (call-as-owner %self (lambda () (buffers:with-buffer b (options:set-local! proced:detail-strip? #t proced:cut-to-view? #t))))
    b))

(define (%layout-view-of b) (find (lambda (v) (and (layout:view-node v) (eq? (views:buffer v) b))) (layout:views)))

;; A list part beside the dashboard takes 55 of every 100 columns, as
;; btop's process box does.
(define (%show-list! dashboard-view)
  (let* ([b (or (%list-buffer) (%make-list!))] [list-view (layout-split:split-view! dashboard-view (layout-split:direction row) b)])
    (layout:set-part-attribute! (layout:view-node dashboard-view) 'weight 9/20)
    (layout:set-part-attribute! (layout:view-node list-view) 'weight 11/20)
    (call-as-owner %self (lambda () (buffers:with-buffer b (options:set-local! proced:format (%compact-format list-view)))))
    list-view))

(define (%cells view)
  (let ([c (or (views:leading-client view) (web:current-client))])
    (if c (views:body-size view c) (values #f #f))))

;; Under 60 cells the view is too narrow for the list beside the
;; dashboard, as on a phone, so the dashboard is shown alone.
(define %narrowest-pair 60)

(commands:define-command (show)
  "Shows *Monitor*, the machine at a glance, in the view the display rules give it, with the monitor's process list beside it when the view is wide enough, and selects the dashboard."
  (let* ([b (or (%dashboard-buffer) (%make-dashboard!))] [existing (%layout-view-of b)]
         [view (or existing (layout:display-buffer b layout:display-in-selected-view))])
    (unless (and existing (%list-buffer) (%layout-view-of (%list-buffer)))
      (let-values ([(columns rows) (%cells view)])
        (if (and columns (< columns %narrowest-pair))
            (begin
              (eq-hashtable-set! %phones view #t)
              (unless (%list-buffer) (%make-list!)))
            (begin
              (eq-hashtable-delete! %phones view)
              (%show-list! view)))))
    (layout:select! view)
    (ask:message "Type ? for the menu")))

(define (%delete-view! v)
  (let ([node (layout:view-node v)])
    (when (and node (not (layout:deletion-refusal node))) (layout:delete-part! node))))

(define (%end-list!)
  (let ([b (%list-buffer)])
    (when b
      (proced:close-strip! b)
      (for-each %delete-view! (filter (lambda (v) (layout:view-node v)) (views:showing b)))
      (buffers:move-to-back! b))))

(commands:define-command (quit)
  "Ends the monitor's arrangement: deletes the process list's views and shows what the dashboard's view showed before."
  (let ([b (%dashboard-buffer)])
    (%end-list!)
    (let ([v (and b (%layout-view-of b))])
      (when v
        (layout:select! v)
        (layout:quit-view)))))

(define (%dashboard-or-raise who)
  (or (%dashboard-buffer) (assertion-violation who "no *Monitor*")))

(define (%title-of p) (%panel-title p))

(define (%pressed-digit)
  (let ([e (keys:command-event)])
    (or (and (string? e) (string->number e)) (commands:prefix-number))))

(commands:define-command (toggle-panel [n (%pressed-digit)])
  "Hides panel N or shows it again: 1 CPU, 2 memory, 3 network, 5 GPU, 6 disks, 7 temperatures, 8 pressure; 4 ends the process list or shows it."
  (let* ([b (%dashboard-or-raise 'monitor:toggle-panel)] [d (%dashboard-of b)] [p (cond [(assv n %digit-panels) => cdr] [else #f])])
    (cond
      [(eqv? n 4)
       (if (and (%list-buffer) (%layout-view-of (%list-buffer)))
           (begin (%end-list!) (ask:message "Panel Processes hidden"))
           (let ([v (%layout-view-of b)])
             (when v (%show-list! v) (ask:message "Panel Processes shown"))))]
      [(not p) (error 'monitor:toggle-panel "No panel ~a" n)]
      [(memq p (%state-hidden d))
       (%state-hidden-set! d (remq p (%state-hidden d)))
       (ask:message (format "Panel ~a shown" (%title-of p)))]
      [else
       (%state-hidden-set! d (cons p (%state-hidden d)))
       (ask:message (format "Panel ~a hidden" (%title-of p)))])
    (%follow-drawing!)))

(commands:define-command (next-preset [n (commands:prefix-number)])
  "Shows the panels of the next entry of monitor:presets, or the Nth after, backward when N is negative."
  (let* ([b (%dashboard-or-raise 'monitor:next-preset)] [d (%dashboard-of b)] [all (presets)]
         [i (modulo (+ (%state-preset d) n) (length all))] [chosen (list-ref all i)])
    (%state-preset-set! d i)
    (%state-hidden-set! d (filter (lambda (p) (not (memq p chosen))) (vector->list (%state-panels d))))
    (ask:message (format "Preset ~a: ~{~a~^, ~}" (+ i 1) (map %title-of chosen)))
    (%follow-drawing!)))

(define (%clicked-or-point who)
  (let* ([e (keys:command-event)] [posn (and (keys:event? e) (keys:event-start e))])
    (if (and posn (views:posn-view posn) (views:posn-point posn))
        (values (views:posn-view posn) (views:posn-point posn))
        (let ([view (%current-view who)]) (values view (views:point view))))))

(define (%panel-node-at view p)
  (let ([doc (buffers:document (views:buffer view))])
    (let loop ([n (document:enclosing doc p)])
      (cond
        [(not n) #f]
        [(eq? (document:node-kind n) %panel-kind) n]
        [else (loop (document:enclosing doc (document:node-start n)))]))))

(commands:define-command (toggle-expanded)
  "Makes the panel at point, or the panel clicked, fill the dashboard with its details; again, puts the dashboard back. Each view keeps its own."
  (let-values ([(view p) (%clicked-or-point 'monitor:toggle-expanded)])
    (unless (%dashboard? (views:buffer view)) (assertion-violation 'monitor:toggle-expanded "not in *Monitor*"))
    (let ([node (%panel-node-at view p)])
      (unless node (error 'monitor:toggle-expanded "No panel at point"))
      (let ([doc (buffers:document (views:buffer view))] [on? (not (%expanded? view node))])
        (for-each (lambda (q) (views:set-node-state! view (document:token doc q) #f)) (%positions-of doc %panel-kind))
        (views:set-node-state! view node on?)
        (%follow-drawing!)))))

(define (%titles view)
  (let ([doc (buffers:document (views:buffer view))] [shown (%placed-panels view)])
    (filter (lambda (p) (memq (%node-panel view (document:enclosing doc p)) shown)) (%positions-of doc %title-kind))))

(define (%move-to-title! who n)
  (let* ([view (%current-view who)] [point (views:point view)] [titles (%titles view)]
         [ahead (if (>= n 0) (filter (lambda (p) (> p point)) titles) (reverse (filter (lambda (p) (< p point)) titles)))]
         [steps (abs n)])
    (cond
      [(= steps 0) (void)]
      [(< (length ahead) steps) (error who (if (>= n 0) "No next panel" "No previous panel"))]
      [else (views:set-point! view (list-ref ahead (- steps 1)))])))

(commands:define-command (next-panel [n (commands:prefix-number)])
  "Moves point to the next drawn panel's title, or the Nth."
  (%move-to-title! 'monitor:next-panel n))

(commands:define-command (previous-panel [n (commands:prefix-number)])
  "Moves point to the previous drawn panel's title, or the Nth before."
  (%move-to-title! 'monitor:previous-panel (- n)))

(define (%now)
  (let ([t (current-time 'time-utc)])
    (+ (time-second t) (/ (time-nanosecond t) 1e9))))

(commands:define-command (toggle-paused)
  "Stops the view's charts at now and takes no reading for it; again, makes them follow now and read again."
  (let ([view (%current-view 'monitor:toggle-paused)])
    (let-values ([(seconds end) (charts:window view %group)])
      (if (eq-hashtable-ref %paused view #f)
          (begin (eq-hashtable-delete! %paused view) (charts:set-window! view %group seconds #f) (ask:message "Monitor resumed"))
          (begin (eq-hashtable-set! %paused view #t) (charts:set-window! view %group seconds (%now)) (ask:message "Monitor paused"))))
    (%follow-drawing!)))

(define (show-window view)
  (let ([b (views:buffer view)])
    (and b (%dashboard? b)
         (let-values ([(seconds end) (charts:window view %group)])
           (format "window ~a s · ~a" (exact (round seconds))
                   (cond [(eq-hashtable-ref %paused view #f) "paused"] [end "held"] [else "live"]))))))

(ui:define-segment window (show show-window))

(transient:define-menu menu "The dashboard's commands." (title "Monitor"))

(commands:define-command (show-menu)
  "Shows monitor:menu."
  (transient:show! menu (%dashboard-buffer)))

(define %intervals '("1" "2" "5" "10"))

(define (%interval-text)
  (let ([b (%dashboard-buffer)])
    (and b (let ([s (buffers:with-buffer b (interval))]) (if (integer? s) (number->string (exact s)) (number->string s))))))

(define (%set-interval! text)
  (let ([b (%dashboard-buffer)])
    (when b
      (buffers:with-buffer b (options:set-local! interval (if text (string->number text) 2))))))

(define (%read-interval question choices)
  (ask:choice question (map (lambda (c) (cons c c)) choices)))

(define (%panel-entries)
  (append
    (map (lambda (e) (transient:staying-command (number->string (car e)) (%panel-title (cdr e)) toggle-panel (car e)))
         (list-head %digit-panels 3))
    (list (transient:staying-command "4" "Processes" toggle-panel 4))
    (map (lambda (e) (transient:staying-command (number->string (car e)) (%panel-title (cdr e)) toggle-panel (car e)))
         (list-tail %digit-panels 3))))

(define (%in-monitor-list?) (%monitor-list? (transient:scope)))

(hooks:add! mode-hook %set-up)
(hooks:add! views:drawn-ranges-changed %drawn-ranges-changed)
(hooks:add! buffers:killed %killed)
(hooks:add! proced:updated %list-updated)
(tables:set! web:stylesheets 'monitor "monitor/monitor.css")
(tables:set! status-line:segments window (status-line:right 45))
(apply transient:add! menu "Panels" (append (%panel-entries) (list (transient:staying-command "P" "Next preset" next-preset 1))))
(transient:add! menu "View"
  (transient:command "RET" "Expand the panel at point" toggle-expanded)
  (transient:staying-command "Z" "Pause" toggle-paused)
  (transient:variable "i" "Interval, seconds" %interval-text %intervals %set-interval! %read-interval)
  (transient:command "g" "Refresh" refresh))
(transient:add! menu "Charts"
  (transient:staying-command "+" "Zoom in" charts:zoom-in)
  (transient:staying-command "-" "Zoom out" charts:zoom-out)
  (transient:staying-command "=" "Reset the window" charts:reset-window))
(apply transient:add! proced:menu "Dashboard"
  (map (lambda (e) (transient:shown-if %in-monitor-list? e))
       (append (%panel-entries) (list (transient:staying-command "N" "Next preset" next-preset 1)))))
(for-each (lambda (k) (keys:bind! keymap k show-menu)) '("?" "h" "<f1>"))
(for-each (lambda (d) (keys:bind! keymap (number->string d) toggle-panel)
                      (keys:bind! processes-keymap (number->string d) toggle-panel))
          (map (lambda (i) (+ i 1)) (iota 8)))
(keys:bind! keymap "P" next-preset)
(keys:bind! keymap "n" next-panel)
(keys:bind! keymap "p" previous-panel)
(keys:bind! keymap "RET" toggle-expanded)
(keys:bind! keymap "e" toggle-expanded)
(keys:bind! keymap "Z" toggle-paused)
(keys:bind! keymap "q" quit)
(keys:bind! keymap "+" charts:zoom-in)
(keys:bind! keymap "-" charts:zoom-out)
(keys:bind! keymap "=" charts:reset-window)
(keys:bind! processes-keymap "Z" proced:toggle-auto-update)
(keys:bind! processes-keymap "q" quit)
(keys:bind! processes-keymap "<f10>" quit)
(keys:bind! %title-keys "<mouse-1>" toggle-expanded)
(keys:bind! %title-keys "<down-mouse-1>" keys:ignore)
(keys:bind! %title-keys "<double-down-mouse-1>" keys:ignore)
(keys:bind! %title-keys "<drag-mouse-1>" keys:ignore)
;; The dashboards' panels start fresh when the module's body runs again,
;; so the dashboards left from before are built again here.
(for-each %build! (filter (lambda (b) (eq? (modes:major-mode b) mode)) (buffers:all)))

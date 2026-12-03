#!tuna
(import (charts) (proced) (machine) (sensors) (metrics) (sampler) (buffers) (document) (views) (layout) (keys)
        (commands) (modes) (options) (hooks) (tables) (haml) (web))

(define %self (current-owner))

(define %group "monitor")

(define-record-type (%panel %make-panel panel?)
  (sealed #t)
  (fields title sources summary charts details))

(define (%make-checked-panel title sources summary charts details)
  (unless (string? title) (assertion-violation 'monitor:panel "not a string" title))
  (for-each (lambda (s) (unless (sampler:source? s) (assertion-violation 'monitor:panel "not a source" s))) sources)
  (unless (or (not summary) (procedure? summary)) (assertion-violation 'monitor:panel "not a procedure" summary))
  (for-each (lambda (c) (unless (charts:chart? c) (assertion-violation 'monitor:panel "not a chart" c)))
            (append charts details))
  (%make-panel title sources summary charts details))

;; Each clause's expressions are bound in the order written, so they are
;; evaluated in that order whatever the constructor's argument order.
(define-syntax panel
  (lambda (x)
    (define (clause-name c)
      (syntax-case c ()
        [(k . rest) (and (identifier? #'k) (memq (syntax->datum #'k) '(title sources summary charts details)))
         (syntax->datum #'k)]
        [_ (syntax-violation 'monitor:panel "not a clause: title, sources, summary, charts or details" x c)]))
    (define (clause-expressions name c)
      (syntax-case c ()
        [(_ e) (memq name '(title summary)) (list #'e)]
        [(_ e ...) (memq name '(sources charts details)) #'(e ...)]
        [_ (syntax-violation 'monitor:panel (format "expected (~a expression)" name) x c)]))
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
         (let ([temps-of (lambda (name)
                           (let ([found (memq name names)])
                             (if found (list-ref temps (- (length names) (length found))) '())))])
           (with-syntax ([((t e) ...) (apply append (map (lambda (ts es) (map list ts es)) temps expressions))]
                         [title (car (temps-of 'title))]
                         [(source ...) (temps-of 'sources)]
                         [summary (let ([ts (temps-of 'summary)]) (if (null? ts) #'#f (car ts)))]
                         [(chart ...) (temps-of 'charts)]
                         [(detail ...) (temps-of 'details)])
             #'(let* ([t e] ...)
                 (%make-checked-panel title (list source ...) summary (list chart ...) (list detail ...))))))]
      [_ (syntax-violation 'monitor:panel "expected (monitor:panel clause ...)" x)])))

(define (%positive? v) (and (real? v) (finite? v) (positive? v)))

(define (%interval-changed seconds) (%follow-drawing!))

(options:define-option interval 2 %positive?
  "Seconds between readings of the sources the panels' summaries read while *Monitor* is drawn." %interval-changed)

(options:define-option cpu-temperature-chips '("k10temp" "coretemp" "zenpower" "cpu_thermal")
  (lambda (v) (and (list? v) (for-all string? v)))
  "Hardware monitor chips whose temperatures the CPU panel shows, by chip name.")

(options:define-option show-container-interfaces? #f boolean?
  "Whether the network panel shows Docker's interfaces: veth, br- and docker0.")

(options:define-option show-processes? #t boolean?
  "Whether monitor:show also shows *Proced*, placed by the display rules.")

(hooks:define-hook mode-hook "Called in each buffer that turns on monitor:mode.")

(tables:define-table keymap "Keys in *Monitor*.")

(tables:define-table %title-keys)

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

(define (%celsius-text c) (format "~a °C" (exact (round c))))

(define (%labels-text labels) (format "~{~a~^ ~}" labels))

(define (%meter label share)
  (let ([share (max 0 (min 1 share))])
    (haml (:meter.monitor-meter ([min "0"] [max "1"] [value (number->string (inexact share))] [aria-label label])
            (%percent share) "%"))))

(define (%entry label . contents)
  (haml (:div.monitor-entry (:dt label) (:dd contents))))

(define (%figure text) (haml (:span.monitor-figure text)))

(define (%share-entry label share)
  (%entry label (%meter label share) " " (%figure (string-append (number->string (%percent share)) "%"))))

(define (%figures entries)
  (and (pair? entries) (haml (:dl.monitor-figures entries))))

(define (%mean xs) (and (pair? xs) (/ (apply + xs) (length xs))))

(define (%latest-values m)
  (filter values (map (lambda (labels) (%latest m labels)) (metrics:label-sets m))))

(define (%cpu-temperature)
  (let ([temperatures (filter values
                        (map (lambda (labels)
                               (and (member (car labels) (cpu-temperature-chips)) (%latest sensors:temperature labels)))
                             (metrics:label-sets sensors:temperature)))])
    (and (pair? temperatures) (apply max temperatures))))

(define (%cpu-summary view)
  (let ([usage (%latest machine:cpu-usage '())])
    (and usage
         (let ([frequency (%mean (%latest-values machine:cpu-frequency))]
               [temperature (%cpu-temperature)]
               [loads (map (lambda (m) (%latest m '()))
                           (list machine:load-average-1 machine:load-average-5 machine:load-average-15))])
           (%figures
             (append
               (list (%share-entry "Busy" usage))
               (if (for-all values loads) (list (%entry "Load" (%figure (format "~{~,2f~^ ~}" loads)))) '())
               (if frequency (list (%entry "Frequency" (%figure (format "~,2f GHz" (/ frequency 1e9))))) '())
               (if temperature (list (%entry "Temperature" (%figure (%celsius-text temperature)))) '())
               (list (%entry "Cores"
                       (haml (:span.monitor-meters
                               (map (lambda (labels)
                                      (let ([share (%latest machine:cpu-core-usage labels)])
                                        (if share (%meter (string-append "CPU " (%labels-text labels)) share) "")))
                                    (metrics:label-sets machine:cpu-core-usage))))))))))))

(define (%memory-summary view)
  (let ([total (%latest machine:memory-total '())] [used (%latest machine:memory-used '())])
    (and total used
         (let ([swap-total (%latest machine:swap-total '())] [swap-free (%latest machine:swap-free '())])
           (%figures
             (append
               (list (%entry "Used" (%meter "Used" (/ used total)) " " (%figure (%bytes-text used)) " of "
                             (%figure (%bytes-text total))))
               (map (lambda (label m)
                      (let ([v (%latest m '())])
                        (if v (%entry label (%figure (%bytes-text v))) "")))
                    '("Available" "Cached" "Buffers")
                    (list machine:memory-available machine:memory-cached machine:memory-buffers))
               (if (and swap-total swap-free (> swap-total 0))
                   (list (%entry "Swap" (%meter "Swap" (/ (- swap-total swap-free) swap-total)) " "
                                 (%figure (%bytes-text (- swap-total swap-free))) " of " (%figure (%bytes-text swap-total))))
                   '())))))))

(define (%pressure-summary view)
  (%figures
    (filter values
      (map (lambda (label some full)
             (let ([s (%latest some '())] [f (%latest full '())])
               (and s (%entry label (%figure (format "~,1f%" (* 100 s))) " some"
                             (if f (list ", " (%figure (format "~,1f%" (* 100 f))) " full") "")))))
           '("CPU" "Memory" "I/O")
           (list machine:cpu-pressure-some machine:memory-pressure-some machine:io-pressure-some)
           (list machine:cpu-pressure-full machine:memory-pressure-full machine:io-pressure-full)))))

(define (%file-system-fill labels)
  (let ([size (%latest machine:file-system-size labels)] [free (%latest machine:file-system-free labels)]
        [available (%latest machine:file-system-available labels)])
    (and size free available (> (+ (- size free) available) 0)
         (/ (- size free) (+ (- size free) available)))))

(define (%disks-summary view)
  (%figures
    (append
      (filter values
        (map (lambda (labels)
               (let ([busy (%latest machine:disk-busy labels)])
                 (and busy (%share-entry (%labels-text labels) busy))))
             (metrics:label-sets machine:disk-busy)))
      (filter values
        (map (lambda (labels)
               (let ([fill (%file-system-fill labels)])
                 (and fill (%share-entry (%labels-text labels) fill))))
             (metrics:label-sets machine:file-system-size))))))

(define (%container-interface? name)
  (define (starts? prefix)
    (and (>= (string-length name) (string-length prefix)) (string=? prefix (substring name 0 (string-length prefix)))))
  (or (starts? "veth") (starts? "br-") (string=? name "docker0")))

(define (%shown-interface? labels)
  (or (show-container-interfaces?) (not (%container-interface? (car labels)))))

(define (%network-summary view)
  (%figures
    (filter values
      (map (lambda (labels)
             (let ([in (%latest machine:network-receive labels)] [out (%latest machine:network-transmit labels)])
               (and in out
                    (%entry (%labels-text labels) "↓ " (%figure (%rate-text in)) " ↑ " (%figure (%rate-text out))))))
           (filter %shown-interface? (metrics:label-sets machine:network-receive))))))

(define (%sensor-name labels) (format "~a ~a" (car labels) (caddr labels)))

(define (%temperatures-summary view)
  (%figures
    (filter values
      (map (lambda (labels)
             (let ([c (%latest sensors:temperature labels)])
               (and c (%entry (%sensor-name labels) (%figure (%celsius-text c))))))
           (metrics:label-sets sensors:temperature)))))

(define (%critical-limits)
  (filter values
    (map (lambda (labels)
           (let ([c (%latest sensors:temperature-crit labels)])
             (and c (cons (string-append (%sensor-name labels) " critical") c))))
         (metrics:label-sets sensors:temperature-crit))))

(define (%gpu-summary view)
  (%figures
    (apply append
      (map (lambda (labels)
             (let ([busy (%latest machine:gpu-busy labels)] [used (%latest machine:gpu-memory-used labels)]
                   [total (%latest machine:gpu-memory-total labels)])
               (append
                 (if busy (list (%share-entry (string-append (%labels-text labels) " busy") busy)) '())
                 (if (and used total (> total 0))
                     (list (%entry (string-append (%labels-text labels) " memory") (%meter "Memory" (/ used total)) " "
                                   (%figure (%bytes-text used)) " of " (%figure (%bytes-text total))))
                     '()))))
           (metrics:label-sets machine:gpu-busy)))))

(define (%time-left-text seconds)
  (let ([minutes (exact (round (/ seconds 60)))])
    (format "~a:~2,'0d" (quotient minutes 60) (remainder minutes 60))))

(define (%battery-summary view)
  (%figures
    (apply append
      (map (lambda (labels)
             (let ([charge (%latest sensors:battery-charge labels)] [plugged (%latest sensors:battery-plugged labels)]
                   [left (%latest sensors:battery-seconds-left labels)])
               (append
                 (if charge (list (%share-entry (%labels-text labels) charge)) '())
                 (if plugged (list (%entry "Power" (if (> plugged 0) "Plugged in" "On battery"))) '())
                 (if (and left (not (and plugged (> plugged 0)))) (list (%entry "Left" (%figure (%time-left-text left)))) '()))))
           (metrics:label-sets sensors:battery-charge)))))

(define cpu-panel
  (panel
    (title "CPU")
    (sources machine:cpu machine:cpufreq machine:load sensors:hwmon)
    (summary %cpu-summary)
    (charts (charts:chart
              (title "Busy by mode")
              (kind stacked-area)
              (range 0 1)
              (series (lambda () (list (charts:series "" machine:cpu-mode-share (lambda (labels) (not (equal? labels '(idle))))))))))
    (details (charts:chart
               (title "Busy by core")
               (range 0 1)
               (series (lambda () (list (charts:series "CPU" machine:cpu-core-usage #f))))))))

(define memory-panel
  (panel
    (title "Memory")
    (sources machine:memory)
    (summary %memory-summary)
    (charts (charts:chart
              (title "Used and available")
              (kind stacked-area)
              (series (lambda () (list (charts:series "used" machine:memory-used '())
                                       (charts:series "available" machine:memory-available '()))))))))

(define pressure-panel
  (panel
    (title "Pressure")
    (sources machine:pressure)
    (summary %pressure-summary)
    (charts (charts:chart
              (title "Some tasks stalled")
              (range 0 1)
              (series (lambda () (list (charts:series "CPU" machine:cpu-pressure-some '())
                                       (charts:series "memory" machine:memory-pressure-some '())
                                       (charts:series "I/O" machine:io-pressure-some '()))))))))

(define disks-panel
  (panel
    (title "Disks")
    (sources machine:disks machine:file-systems)
    (summary %disks-summary)
    (charts (charts:chart
              (title "Read and written")
              (series (lambda () (list (charts:series "read" machine:disk-read #f)
                                       (charts:series "written" machine:disk-write #f))))))
    (details (charts:chart
               (title "Busy")
               (range 0 1)
               (series (lambda () (list (charts:series "" machine:disk-busy #f))))))))

(define network-panel
  (panel
    (title "Network")
    (sources machine:network)
    (summary %network-summary)
    (charts (charts:chart
              (title "Received and sent")
              (series (lambda () (list (charts:series "received" machine:network-receive %shown-interface?)
                                       (charts:series "sent" machine:network-transmit %shown-interface?))))))))

(define temperatures-panel
  (panel
    (title "Temperatures")
    (sources sensors:hwmon)
    (summary %temperatures-summary)
    (charts (charts:chart
              (title "Temperatures")
              (series (lambda () (list (charts:series "" sensors:temperature #f))))
              (limits %critical-limits)))))

(define gpu-panel
  (panel
    (title "GPU")
    (sources machine:gpu)
    (summary %gpu-summary)
    (charts (charts:chart
              (title "Busy")
              (range 0 1)
              (series (lambda () (list (charts:series "" machine:gpu-busy #f))))))
    (details (charts:chart
               (title "Memory in use")
               (series (lambda () (list (charts:series "" machine:gpu-memory-used #f))))))))

(define battery-panel
  (panel
    (title "Battery")
    (sources sensors:batteries)
    (summary %battery-summary)
    (charts (charts:chart
              (title "Charge")
              (range 0 1)
              (series (lambda () (list (charts:series "" sensors:battery-charge #f))))))))

(define (%panels-changed value)
  (for-each %build! (%dashboards-live)))

(options:define-option panels
  (list cpu-panel memory-panel pressure-panel disks-panel network-panel temperatures-panel gpu-panel battery-panel)
  (lambda (v) (and (list? v) (for-all panel? v)))
  "The panels *Monitor* shows, in order." %panels-changed)

;; A dashboard's panels are those of monitor:panels when it was built, so
;; its nodes' indexes name them until the option changes and it is built
;; again.
(define %dashboards (make-weak-eq-hashtable))

(define (%dashboard? b)
  (and (buffers:buffer? b) (buffers:live? b) (eq? (modes:major-mode b) mode) (eq-hashtable-contains? %dashboards b)))

(define (%dashboards-live) (filter %dashboard? (buffers:all)))

(define (%panel-at b index)
  (let ([panels (eq-hashtable-ref %dashboards b '#())])
    (and (fixnum? index) (fx< -1 index (vector-length panels)) (vector-ref panels index))))

(define (%node-panel view node)
  (%panel-at (views:buffer view) (document:node-attribute node 'index #f)))

(define (%failure? c)
  (not (or (cancelled? c) (warning-only? c))))

;; A summary that raised would raise at every screen, so it is reported
;; once and draws nothing until the panels are set again.
(define %failed (make-weak-eq-hashtable))

(define (%summary-of p view)
  (and (not (eq-hashtable-contains? %failed p))
       (guard (c [(%failure? c) (eq-hashtable-set! %failed p #t) (report c) #f])
         (let ([s ((%panel-summary p) view)])
           (unless (or (not s) (html? s))
             (assertion-violation 'monitor:panel "a summary returned what is neither (haml) nor #f" s))
           s))))

(define (%shown? view panel-node)
  (let ([p (%node-panel view panel-node)])
    (and p (or (not (%panel-summary p)) (and (%summary-of p view) #t)))))

(define (%expanded? view panel-node) (and (views:node-state view panel-node #f) #t))

(define %drawn-summary (make-thread-parameter #f))

(define (%draw-grid node view)
  (haml (:div.monitor-grid (views:draw-children view node))))

(define (%draw-panel node view)
  (let* ([p (%node-panel view node)] [summary (and p (%panel-summary p) (%summary-of p view))])
    (if (and p (or summary (not (%panel-summary p))))
        (parameterize ([%drawn-summary summary])
          (haml (:section.monitor-panel ([data-expanded (%expanded? view node)]) (views:draw-children view node))))
        (haml (:section.monitor-panel ([hidden]))))))

(define (%enclosing view node)
  (document:enclosing (buffers:document (views:buffer view)) (document:node-start node)))

(define (%draw-title node view)
  (let ([p (%node-panel view node)])
    (haml (:h2.monitor-panel-title
            (:button.monitor-panel-toggle ([type "button"] [tabindex "-1"]
                                           [aria-expanded (if (%expanded? view (%enclosing view node)) "true" "false")])
              (if p (%panel-title p) ""))))))

(define (%draw-summary node view)
  (haml (:div.monitor-summary (or (%drawn-summary) ""))))

(define (%draw-details node view)
  (if (%expanded? view (%enclosing view node))
      (haml (:div.monitor-details (views:draw-children view node)))
      (haml (:div.monitor-details ([hidden])))))

(buffers:define-kind grid (content nodes) (whole) (draw %draw-grid))

(buffers:define-kind %panel-node (content nodes) (draw %draw-panel))

(buffers:define-kind %title (content atom) (keymap %title-keys) (draw %draw-title))

(buffers:define-kind %summary (content atom) (draw %draw-summary))

;; The charts drawn only while their panel is expanded are no stops, so
;; point never rests where nothing is drawn.
(buffers:define-kind %details (content nodes) (stops none) (draw %draw-details))

(define (%kind-name constructor) (buffers:kind-name (buffers:constructor-kind constructor)))

(define %panel-kind (%kind-name %panel-node))

(define %title-kind (%kind-name %title))

(define %chart-kind (%kind-name charts:atom))

(define (%chart-atom) (charts:atom (list (cons 'group %group))))

(define (%datum panels)
  (apply grid '()
    (map (lambda (p i)
           (let ([index (list (cons 'index i))])
             (apply %panel-node index
               (append (list (%title index))
                       (if (%panel-summary p) (list (%summary index)) '())
                       (map (lambda (c) (%chart-atom)) (%panel-charts p))
                       (if (null? (%panel-details p))
                           '()
                           (list (apply %details '() (map (lambda (c) (%chart-atom)) (%panel-details p)))))))))
         panels (iota (length panels)))))

(define (%positions-of doc kind)
  (filter (lambda (p) (let ([t (document:token doc p)]) (and (document:node? t) (eq? (document:node-kind t) kind))))
          (iota (document:length doc))))

(define (%build! b)
  (let ([panels (panels)])
    (eq-hashtable-set! %dashboards b (list->vector panels))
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

(define (%summary-sources b)
  (%distinct (apply append (map %panel-sources (vector->list (eq-hashtable-ref %dashboards b '#()))))))

(define %wanted (make-eq-hashtable))

;; The wants are the plugin's whoever changes what is drawn, so the last
;; dashboard hidden takes them back.
(define (%follow-drawing!)
  (call-as-owner %self
    (lambda ()
      (let ([wants (make-eq-hashtable)])
        (for-each
          (lambda (b)
            (when (views:drawn? b)
              (let ([seconds (buffers:with-buffer b (interval))])
                (for-each (lambda (s) (hashtable-update! wants s (lambda (old) (if old (min old seconds) seconds)) #f))
                          (%summary-sources b)))))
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

(define (%current-view who)
  (let ([view (views:current)])
    (unless (and view (%dashboard? (views:buffer view)))
      (assertion-violation who "not in *Monitor*"))
    view))

(commands:define-command (refresh)
  "Reads every source the panels' summaries read at once; the charts' sources follow their charts."
  (for-each (lambda (s) (when (sampler:interval s) (sampler:read-now! s)))
            (%summary-sources (views:buffer (%current-view 'monitor:refresh)))))

(define (%set-up)
  (options:set-local! buffers:revert-function refresh))

(define (%make-dashboard!)
  (let ([b (buffers:make "*Monitor*" (grid '()))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    (%build! b)
    b))

(commands:define-command (show)
  "Shows *Monitor*, the machine at a glance, making it when there is none, and selects its view; with monitor:show-processes?, also shows *Proced*, placed by the display rules."
  (let ([view (layout:display-buffer (or (find %dashboard? (buffers:all)) (%make-dashboard!)))])
    (layout:select! view)
    (when (show-processes?) (proced:display))))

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
  "Makes the panel at point, or the panel clicked, span the view's width with taller charts and its details; again, puts it back in the grid. Each view keeps its own."
  (let-values ([(view p) (%clicked-or-point 'monitor:toggle-expanded)])
    (unless (%dashboard? (views:buffer view)) (assertion-violation 'monitor:toggle-expanded "not in *Monitor*"))
    (let ([node (%panel-node-at view p)])
      (unless node (error 'monitor:toggle-expanded "No panel at point"))
      (views:set-node-state! view node (not (%expanded? view node))))))

(define (%titles view)
  (let ([doc (buffers:document (views:buffer view))])
    (filter (lambda (p) (%shown? view (document:enclosing doc p))) (%positions-of doc %title-kind))))

(define (%move-to-title! who n)
  (let* ([view (%current-view who)] [point (views:point view)] [titles (%titles view)]
         [ahead (if (>= n 0) (filter (lambda (p) (> p point)) titles) (reverse (filter (lambda (p) (< p point)) titles)))]
         [steps (abs n)])
    (cond
      [(= steps 0) (void)]
      [(< (length ahead) steps) (error who (if (>= n 0) "No next panel" "No previous panel"))]
      [else (views:set-point! view (list-ref ahead (- steps 1)))])))

(commands:define-command (next-panel [n (commands:prefix-number)])
  "Moves point to the next panel's title, or the Nth."
  (%move-to-title! 'monitor:next-panel n))

(commands:define-command (previous-panel [n (commands:prefix-number)])
  "Moves point to the previous panel's title, or the Nth before."
  (%move-to-title! 'monitor:previous-panel (- n)))

(define (%now)
  (let ([t (current-time 'time-utc)])
    (+ (time-second t) (/ (time-nanosecond t) 1e9))))

(commands:define-command (toggle-frozen)
  "Ends the window of every chart in the view at now, so no chart is live and readings stop moving them; again, makes them follow now."
  (let ([view (%current-view 'monitor:toggle-frozen)])
    (let-values ([(seconds end) (charts:window view %group)])
      (charts:set-window! view %group seconds (if end #f (%now))))))

(hooks:add! mode-hook %set-up)
(hooks:add! views:drawn-ranges-changed %drawn-ranges-changed)
(hooks:add! buffers:killed %killed)
(tables:set! web:stylesheets 'monitor "monitor/monitor.css")
(keys:bind! keymap "n" next-panel)
(keys:bind! keymap "p" previous-panel)
(keys:bind! keymap "RET" toggle-expanded)
(keys:bind! keymap "e" toggle-expanded)
(keys:bind! keymap "f" toggle-frozen)
(keys:bind! keymap "+" charts:zoom-in)
(keys:bind! keymap "-" charts:zoom-out)
(keys:bind! keymap "=" charts:reset-window)
(keys:bind! %title-keys "<mouse-1>" toggle-expanded)
(keys:bind! %title-keys "<down-mouse-1>" keys:ignore)
(keys:bind! %title-keys "<double-down-mouse-1>" keys:ignore)
(keys:bind! %title-keys "<drag-mouse-1>" keys:ignore)
;; The dashboards' panels start fresh when the module's body runs again,
;; so the dashboards left from before are built again here.
(for-each %build! (filter (lambda (b) (eq? (modes:major-mode b) mode)) (buffers:all)))

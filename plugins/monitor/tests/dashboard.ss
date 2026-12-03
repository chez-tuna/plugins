(import (tuna) (test) (test-runner) (test-user) (monitor) (monitor-test) (charts) (machine) (sensors) (metrics) (sampler)
        (buffers) (document) (views) (layout) (layout-split) (options) (json) (echo-area) (minibuffer) (completion)
        (command-picker))

(monitor-test:use-fixtures!)
(options:set! charts:interval 0.2)

(define (view) (monitor-test:view))

(define (show!)
  (monitor:show)
  (test-user:settle))

(define (current-seconds) (time-second (current-time 'time-utc)))

(define (field json name) (cdr (assoc name json)))

(define (chart-elements)
  (filter (lambda (e) (test-user:element-attribute e "chart")) (test-user:elements (test-user:screen) "charts-atom")))

(define (chart-titled title)
  (find (lambda (c) (equal? title (field c "title")))
        (map (lambda (e) (string->json (test-user:element-attribute e "chart"))) (chart-elements))))

(define (series-names chart) (map (lambda (s) (field s "name")) (vector->list (field chart "series"))))

(define (wanted-by-charts? source) (exists (lambda (w) (equal? (car w) '(charts))) (sampler:wants source)))

(define (title-at-point)
  (let ([at (filter (lambda (e) (member "primary" (split (or (test-user:element-attribute e "class") ""))))
                    (test-user:elements (test-user:screen) "at-cursor"))])
    (and (pair? at)
         (let ([titles (test-user:elements (car at) "monitor-panel-toggle")])
           (and (pair? titles) (test-user:element-text (car titles)))))))

(define (split s)
  (let loop ([cs (string->list s)] [word '()] [acc '()])
    (cond
      [(null? cs) (reverse (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [(char=? (car cs) #\space) (loop (cdr cs) '() (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [else (loop (cdr cs) (cons (car cs) word) acc)])))

(define (container? name)
  (or (and (>= (string-length name) 4) (string=? "veth" (substring name 0 4)))
      (and (>= (string-length name) 3) (string=? "br-" (substring name 0 3)))
      (string=? name "docker0")))

(define (names-container? names)
  (exists (lambda (name) (exists container? (split name))) names))

(define (panel-elements)
  (filter (lambda (p) (not (test-user:element-attribute p "hidden"))) (test-user:elements (test-user:screen) "monitor-panel")))

(define (panel-titled title)
  (find (lambda (p) (exists (lambda (t) (string=? title (test-user:element-text t))) (test-user:elements p "monitor-panel-toggle")))
        (panel-elements)))

(define (tagged element tag)
  (if (and (pair? element) (symbol? (car element)))
      (let ([below (apply append (map (lambda (child) (tagged child tag)) (cdr element)))])
        (if (eq? (car element) tag) (cons element below) below))
      '()))

(define (summary-names title)
  (map test-user:element-text (tagged (panel-titled title) 'dt)))

(test "M-x monitor shows *Monitor* and selects its view; with monitor:show-processes?, *Proced* is shown by the display rules"
  (options:set! monitor:show-processes? #t)
  (test-user:press! "M-x")
  (test-user:type! "monitor:show")
  (test-user:press! "RET")
  (check-equal? "*Monitor*" (buffers:name (views:buffer (view))))
  (let ([proced-views (views:showing (buffers:find "*Proced*"))])
    (check-equal? 1 (length proced-views))
    (check (not (eq? (car proced-views) (view)))))
  (options:set! monitor:show-processes? #f)
  (monitor-test:reset!)
  (show!)
  (check-equal? "*Monitor*" (buffers:name (views:buffer (view))))
  (check-equal? #f (buffers:find "*Proced*"))
  (monitor-test:reset!))

(test "while *Monitor* is drawn the summaries' sources are wanted every monitor:interval, and its charts want theirs"
  (show!)
  (for-each (lambda (s) (check-equal? 0.2 (monitor-test:wanted-by-monitor s))) (monitor-test:summary-sources))
  (check (wanted-by-charts? machine:cpu))
  (buffers:with-buffer (monitor-test:dashboard) (options:set-local! monitor:interval 0.5))
  (let ([b (monitor-test:dashboard)])
    (layout:switch-to-buffer (buffers:make (buffers:free-name "elsewhere") ""))
    (test-user:settle)
    (test-runner:wait-until (lambda () (not (monitor-test:wanted-by-monitor machine:memory))))
    (layout:switch-to-buffer b)
    (test-user:settle)
    (test-runner:wait-until (lambda () (monitor-test:wanted-by-monitor machine:memory))))
  (for-each (lambda (s) (check-equal? 0.5 (monitor-test:wanted-by-monitor s))) (monitor-test:summary-sources))
  (options:set! monitor:interval 0.3)
  (for-each (lambda (s) (check-equal? 0.5 (monitor-test:wanted-by-monitor s))) (monitor-test:summary-sources))
  (options:set! monitor:interval 0.2)
  (monitor-test:reset!))

(test "*Monitor* not drawn reads nothing for it; drawn again, it wants again; killed, it wants nothing"
  (show!)
  (let ([b (monitor-test:dashboard)])
    (layout:switch-to-buffer (buffers:make (buffers:free-name "elsewhere") ""))
    (test-user:settle)
    (test-runner:wait-until (lambda () (not (exists monitor-test:wanted-by-monitor (monitor-test:summary-sources)))))
    (test-runner:wait-until (lambda () (not (wanted-by-charts? machine:cpu))))
    (layout:switch-to-buffer b)
    (test-user:settle)
    (test-runner:wait-until (lambda () (for-all monitor-test:wanted-by-monitor (monitor-test:summary-sources))))
    (buffers:kill! b)
    (check (not (exists monitor-test:wanted-by-monitor (monitor-test:summary-sources))))
    (check (not (wanted-by-charts? machine:cpu))))
  (monitor-test:reset!))

(test "with 16 cores, no battery and an amdgpu card, the panels are CPU with 16 meters, memory, pressure, disks, network, temperatures and GPU"
  (show!)
  (monitor-test:wait-for-rates!)
  (test-runner:wait-until
    (lambda ()
      (test-user:settle)
      (equal? '("CPU" "Memory" "Pressure" "Disks" "Network" "Temperatures" "GPU") (monitor-test:panels-shown))))
  (check-equal? 16 (length (test-user:elements (car (test-user:elements (panel-titled "CPU") "monitor-meters")) "monitor-meter")))
  (test-runner:wait-until (lambda () (test-user:settle) (pair? (series-names (chart-titled "Busy by mode")))))
  (let ([modes (series-names (chart-titled "Busy by mode"))])
    (check (member "user" modes))
    (check (not (member "idle" modes))))
  (monitor-test:reset!))

(test "the network panel leaves out veth, br- and docker0 interfaces; monitor:show-container-interfaces? shows them with their history"
  (show!)
  (monitor-test:wait-for-rates!)
  (test-runner:wait-until (lambda () (test-user:settle) (pair? (series-names (chart-titled "Received and sent")))))
  (let ([names (series-names (chart-titled "Received and sent"))])
    (check (member "received enp2s0" names))
    (check (not (names-container? names))))
  (check (member "enp2s0" (summary-names "Network")))
  (check (not (names-container? (summary-names "Network"))))
  (options:set! monitor:show-container-interfaces? #t)
  (test-user:settle)
  (let* ([chart (chart-titled "Received and sent")]
         [veth (find (lambda (s) (equal? "received vethf30521e" (field s "name"))) (vector->list (field chart "series")))])
    (check (names-container? (series-names chart)))
    (check (> (vector-length (field veth "points")) 0)))
  (check (member "docker0" (summary-names "Network")))
  (options:set! monitor:show-container-interfaces? #f)
  (monitor-test:reset!))

(test "n and p move point to the next and previous shown panel's title, with a count; past the ends they say so"
  (show!)
  (monitor-test:wait-for-rates!)
  (test-runner:wait-until (lambda () (test-user:settle) (member "GPU" (monitor-test:panels-shown))))
  (check-equal? "CPU" (title-at-point))
  (test-user:press! "n")
  (check-equal? "Memory" (title-at-point))
  (test-user:press! "C-u 3 n")
  (check-equal? "Network" (title-at-point))
  (test-user:press! "p")
  (check-equal? "Disks" (title-at-point))
  (test-user:press! "n n n")
  (check-equal? "GPU" (title-at-point))
  (check-equal? '("No next panel") (map condition-message (test-runner:reports-during (lambda () (test-user:press! "n")))))
  (check-equal? "GPU" (title-at-point))
  (test-user:press! "C-u 6 p")
  (check-equal? "CPU" (title-at-point))
  (check-equal? '("No previous panel") (map condition-message (test-runner:reports-during (lambda () (test-user:press! "p")))))
  (monitor-test:reset!))

(define (expanded? title)
  (and (test-user:element-attribute (panel-titled title) "data-expanded") #t))

(test "RET or e on a title expands its panel, with its details, and again puts it back; each view keeps its own"
  (show!)
  (monitor-test:wait-for-rates!)
  (check (not (expanded? "CPU")))
  (check-equal? #f (chart-titled "Busy by core"))
  (test-user:press! "RET")
  (check (expanded? "CPU"))
  (check-equal? "true" (test-user:element-attribute (car (test-user:elements (panel-titled "CPU") "monitor-panel-toggle")) "aria-expanded"))
  (test-runner:wait-until (lambda () (test-user:settle) (let ([c (chart-titled "Busy by core")]) (and c (= 16 (length (series-names c)))))))
  (test-user:press! "e")
  (check (not (expanded? "CPU")))
  (check-equal? #f (chart-titled "Busy by core"))
  (test-user:press! "RET")
  (let* ([left (view)] [right (layout-split:split-view! left (layout-split:direction row))]
         [cpu (lambda () (document:enclosing (buffers:document (monitor-test:dashboard)) (views:point left)))])
    (test-user:settle)
    (check (views:node-state right (cpu) #f))
    (layout:select! right)
    (test-user:press! "RET")
    (check (views:node-state left (cpu) #f))
    (check (not (views:node-state right (cpu) #f))))
  (monitor-test:reset!))

(define (toggle-of title) (car (test-user:elements (panel-titled title) "monitor-panel-toggle")))

(test "a click on a title expands its panel and leaves point and the region"
  (show!)
  (monitor-test:wait-for-rates!)
  (let ([cpu (views:point (view))])
    (test-user:click-element! (toggle-of "Memory"))
    (check (expanded? "Memory"))
    (check-equal? cpu (views:point (view)))
    (check-equal? #f (views:mark (view)))
    (test-user:click-element! (toggle-of "Memory"))
    (check (not (expanded? "Memory"))))
  (monitor-test:reset!))

(test "+, - and = zoom every chart of the dashboard in the view, f ends them at now and again follows now"
  (show!)
  (let ([t (current-seconds)])
    (metrics:record! machine:network-receive '("old0") 1.0 (- t 500))
    (metrics:record! machine:network-receive '("old0") 1.0 (- t 499)))
  (test-user:press! "+")
  (let-values ([(seconds end) (charts:window (view) "monitor")]) (check-equal? '(30 #f) (list seconds end)))
  (test-user:press! "-")
  (let-values ([(seconds end) (charts:window (view) "monitor")]) (check (= 60 seconds)) (check-equal? #f end))
  (test-user:press! "-")
  (let-values ([(seconds end) (charts:window (view) "monitor")]) (check (= 120 seconds)) (check-equal? #f end))
  (test-user:press! "=")
  (let-values ([(seconds end) (charts:window (view) "monitor")]) (check-equal? '(60 #f) (list seconds end)))
  (check (wanted-by-charts? machine:cpu))
  (test-user:press! "f")
  (let-values ([(seconds end) (charts:window (view) "monitor")])
    (check (real? end))
    (check (< (abs (- end (current-seconds))) 5)))
  (check (not (wanted-by-charts? machine:cpu)))
  (check-equal? 0.2 (monitor-test:wanted-by-monitor machine:cpu))
  (test-user:press! "f")
  (let-values ([(seconds end) (charts:window (view) "monitor")]) (check-equal? '(60 #f) (list seconds end)))
  (check (wanted-by-charts? machine:cpu))
  (monitor-test:reset!))

(test "g reads every summary source at once; q buries *Monitor*"
  (show!)
  (options:set! monitor:interval 3600)
  (let* ([sources (list machine:load machine:cpufreq machine:file-systems sensors:batteries)])
    (test-runner:wait-until (lambda () (for-all sampler:last-time sources)))
    (let ([before (map sampler:last-time sources)])
      (test-user:press! "g")
      (test-runner:wait-until (lambda () (for-all (lambda (s t) (not (eqv? t (sampler:last-time s)))) sources before)))))
  (options:set! monitor:interval 0.2)
  (test-user:press! "q")
  (check (buffers:live? (monitor-test:dashboard)))
  (check-equal? '() (views:showing (monitor-test:dashboard)))
  (monitor-test:reset!))

(test "the temperatures chart draws each sensor's critical limit as a line, and nothing is reported"
  (let ([reports (test-runner:reports-during
                   (lambda ()
                     (show!)
                     (monitor-test:wait-for-rates!)
                     (test-runner:wait-until
                       (lambda () (test-user:settle) (let ([c (chart-titled "Temperatures")]) (and c (pair? (vector->list (field c "limits")))))))))])
    (check-equal? '() reports))
  (let ([limits (vector->list (field (chart-titled "Temperatures") "limits"))])
    (check (for-all (lambda (l) (string? (field l "label"))) limits))
    (check (exists (lambda (l) (> (field l "value") 50)) limits)))
  (monitor-test:reset!))

(define load-chart
  (charts:chart
    (series (lambda () (list (charts:series "1 min" machine:load-average-1 '()))))))

(test "a user's panel added to monitor:panels is drawn in its place; one with no summary is always drawn"
  (let ([before (monitor:panels)])
    (options:set! monitor:panels (append before (list (monitor:panel (title "Load") (sources machine:load) (charts load-chart)))))
    (show!)
    (monitor-test:wait-for-rates!)
    (test-runner:wait-until (lambda () (test-user:settle) (equal? "Load" (car (last-pair (monitor-test:panels-shown))))))
    (options:set! monitor:panels (cons (monitor:panel (title "First")) before))
    (test-user:settle)
    (check-equal? "First" (car (monitor-test:panels-shown)))
    (check (not (member "Load" (monitor-test:panels-shown))))
    (options:set! monitor:panels before))
  (monitor-test:reset!))

(test "the panels are read again when monitor:panels changes: a panel taken out takes its sources' wants with it"
  (show!)
  (options:set! monitor:panels (list monitor:memory-panel))
  (test-user:settle)
  (check-equal? 0.2 (monitor-test:wanted-by-monitor machine:memory))
  (check-equal? #f (monitor-test:wanted-by-monitor machine:network))
  (test-runner:wait-until (lambda () (not (wanted-by-charts? machine:cpu))))
  (options:unset! monitor:panels)
  (test-user:settle)
  (check-equal? 0.2 (monitor-test:wanted-by-monitor machine:network))
  (monitor-test:reset!))

(define (raising view) (error 'raising "the summary failed"))

(test "a summary that raises is reported once and its panel is not drawn"
  (let ([before (monitor:panels)])
    (let ([reports (test-runner:reports-during
                     (lambda ()
                       (options:set! monitor:panels (list (monitor:panel (title "Broken") (summary raising)) monitor:memory-panel))
                       (show!)
                       (test-user:press! "C-n C-p")
                       (test-user:settle)))])
      (check-equal? '("the summary failed") (map condition-message reports)))
    (check (not (member "Broken" (monitor-test:panels-shown))))
    (options:set! monitor:panels before))
  (monitor-test:reset!))

(test "a panel is an expression, its clauses evaluated in the order written; its parts are checked"
  (let* ([order '()]
         [note (lambda (clause value) (set! order (cons clause order)) value)]
         [p (monitor:panel (charts (note 'charts load-chart)) (title (note 'title "T")) (sources (note 'sources machine:load)))])
    (check (monitor:panel? p))
    (check-equal? '(charts title sources) (reverse order)))
  (check-raises assertion-violation? (monitor:panel (title 'name)))
  (check-raises assertion-violation? (monitor:panel (title "T") (sources 'source)))
  (check-raises assertion-violation? (monitor:panel (title "T") (summary "text")))
  (check-raises assertion-violation? (monitor:panel (title "T") (charts 'chart)))
  (check-raises assertion-violation? (monitor:panel (title "T") (details 'chart))))

(test "a killed *Monitor* is collected"
  (show!)
  (monitor-test:wait-for-rates!)
  (test-user:press! "RET")
  (let ([shown (weak-cons (monitor-test:dashboard) '())])
    (buffers:kill! (car shown))
    (test-user:settle)
    (test-runner:wait-until
      (lambda ()
        (test-runner:collect-garbage)
        (bwp-object? (car shown)))))
  (monitor-test:reset!))

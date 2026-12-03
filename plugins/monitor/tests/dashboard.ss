(import (tuna) (test) (test-runner) (test-user) (monitor) (monitor-test) (charts) (machine) (sensors) (metrics) (sampler)
        (proced) (transient) (buffers) (document) (views) (layout) (layout-split) (modes) (keys) (options) (haml)
        (echo-area) (minibuffer) (completion) (command-picker))

(monitor-test:use-fixtures!)
(options:set! charts:interval 0.2)

(define (view) (monitor-test:view))

(define (show!)
  (monitor:show)
  (test-user:settle))

(define (message)
  (test-user:settle)
  (let ([m (test-user:elements (test-user:screen) "echo-area-message")])
    (and (pair? m) (test-user:element-text (car m)))))

(define (list-buffer) (buffers:find "*Monitor processes*"))

(define (list-views)
  (let ([b (list-buffer)]) (if b (filter layout:view-node (views:showing b)) '())))

(define (dashboard-views) (filter layout:view-node (views:showing (monitor-test:dashboard))))

(define (screen-groups)
  (test-user:settle)
  (map (lambda (g)
         (list (let ([h (test-user:elements g "transient-heading")]) (and (pair? h) (test-user:element-text (car h))))
               (length (test-user:elements g "transient-entry"))))
       (test-user:elements (test-user:screen) "transient-group")))

(test "M-x monitor shows *Monitor* in the selected view, the monitor's process list beside it, and says how to get the menu"
  (test-user:press! "M-x")
  (test-user:type! "monitor:show")
  (test-user:press! "RET")
  (check-equal? "*Monitor*" (buffers:name (views:buffer (view))))
  (check (eq? monitor:mode (modes:major-mode (monitor-test:dashboard))))
  (check-equal? 1 (length (list-views)))
  (check (eq? proced:mode (modes:major-mode (list-buffer))))
  (check-equal? "Type ? for the menu" (message)))

(test "M-x monitor again selects the dashboard and makes no second list"
  (layout:select! (car (list-views)))
  (show!)
  (check-equal? "*Monitor*" (buffers:name (views:buffer (view))))
  (check-equal? 1 (length (list-views))))

(test "in the list, monitor:processes-mode binds the panel digits, Z to proced's auto update, q and <f10> to end the arrangement, and leaves i to proced"
  (let ([v (car (list-views))])
    (check (views:with-view v (lambda () (modes:on? monitor:processes-mode v))))
    (check-equal? (append (map (lambda (i) monitor:toggle-panel) (iota 8)) (list proced:toggle-auto-update monitor:quit monitor:quit #f))
      (map (lambda (k) (keys:lookup-in (list monitor:processes-keymap) k)) '("1" "2" "3" "4" "5" "6" "7" "8" "Z" "q" "<f10>" "i")))))

(test "the dashboard's keys: ? h <f1> the menu, digits the panels, P presets, n p panels, RET e expand, Z pause, q quit, + - = zoom"
  (check-equal? (list monitor:show-menu monitor:show-menu monitor:show-menu monitor:toggle-panel monitor:next-preset monitor:next-panel
                      monitor:previous-panel monitor:toggle-expanded monitor:toggle-expanded monitor:toggle-paused monitor:quit
                      charts:zoom-in charts:zoom-out charts:reset-window)
    (map (lambda (k) (keys:lookup-in (list monitor:keymap) k)) '("?" "h" "<f1>" "2" "P" "n" "p" "RET" "e" "Z" "q" "+" "-" "="))))

(test "a digit hides its panel and says so; again shows it; 4 ends the list and makes it again"
  (layout:select! (car (dashboard-views)))
  (test-user:press! "2")
  (check-equal? "Panel Memory hidden" (message))
  (test-user:press! "2")
  (check-equal? "Panel Memory shown" (message))
  (test-user:press! "4")
  (check-equal? '() (list-views))
  (check-equal? "Panel Processes hidden" (message))
  (test-user:press! "4")
  (check-equal? 1 (length (list-views)))
  (check-equal? "Panel Processes shown" (message)))

(test "P shows the next preset's panels, a negative prefix the one before"
  (layout:select! (car (dashboard-views)))
  (test-user:press! "P")
  (check-equal? "Preset 2: CPU, Memory, Network" (message))
  (test-user:press! "C-u - P")
  (check-equal? "Preset 1: CPU, Memory, Network, Disks, Temperatures, Pressure, GPU, Battery" (message)))

(test "? shows monitor:menu: Panels, View and Charts, none over 12 entries"
  (layout:select! (car (dashboard-views)))
  (test-user:press! "?")
  (let ([groups (screen-groups)])
    (check-equal? '("Panels" "View" "Charts") (map car groups))
    (check (for-all (lambda (g) (<= 1 (cadr g) 12)) groups)))
  (test-user:press! "C-g"))

(test "in the monitor's list, proced's menu adds a Dashboard group; in *Proced* it does not"
  (layout:select! (car (list-views)))
  (test-user:press! "?")
  (check (member "Dashboard" (map car (screen-groups))))
  (test-user:press! "C-g")
  (proced:show)
  (test-user:settle)
  (test-user:press! "?")
  (check (not (member "Dashboard" (map car (screen-groups)))))
  (test-user:press! "C-g")
  (buffers:kill! (buffers:find "*Proced*"))
  (test-user:settle))

(test "Z pauses: the charts stop at now and the panels' sources are no longer wanted; again resumes"
  (layout:select! (car (dashboard-views)))
  (test-user:settle)
  (test-runner:wait-until (lambda () (monitor-test:wanted-by-monitor machine:cpu)))
  (test-user:press! "Z")
  (let-values ([(seconds end) (charts:window (view) "monitor")])
    (check end))
  (test-runner:wait-until (lambda () (not (monitor-test:wanted-by-monitor machine:cpu))))
  (test-user:press! "Z")
  (let-values ([(seconds end) (charts:window (view) "monitor")])
    (check-equal? #f end))
  (test-runner:wait-until (lambda () (monitor-test:wanted-by-monitor machine:cpu))))

(test "q in the dashboard ends the arrangement: the list's views go, and the view shows what it showed before"
  (layout:select! (car (dashboard-views)))
  (test-user:press! "q")
  (check-equal? '() (list-views))
  (check (not (equal? "*Monitor*" (buffers:name (views:buffer (view)))))))

(test "q in the list ends it too"
  (show!)
  (layout:select! (car (list-views)))
  (test-user:press! "q")
  (check-equal? '() (list-views))
  (monitor-test:reset!))

(define (chart) (charts:chart (series (lambda () '()))))

(test "a panel is an expression, its clauses evaluated in the order written; it needs a title and a key row; its parts are checked"
  (let ([order '()])
    (monitor:panel (key-row (begin (set! order (cons 'key-row order)) (lambda () #f)))
                   (title (begin (set! order (cons 'title order)) "T")))
    (check-equal? '(key-row title) (reverse order)))
  (check (monitor:panel? (monitor:panel (title "T") (key-row (lambda () #f)) (charts (chart)) (weight 3) (span))))
  (check-raises assertion-violation? (monitor:panel (title 'T) (key-row (lambda () #f))))
  (check-raises assertion-violation? (monitor:panel (title "T") (key-row (lambda () #f)) (weight 0)))
  (check-raises assertion-violation? (monitor:panel (title "T") (key-row (lambda () #f)) (full-extra 'x))))

(test "the default panels are in priority order, and the presets' first is all of them"
  (check-equal? (list monitor:cpu-panel monitor:memory-panel monitor:network-panel monitor:disks-panel monitor:temperatures-panel
                      monitor:pressure-panel monitor:gpu-panel monitor:battery-panel)
    (monitor:panels))
  (check-equal? (monitor:panels) (car (monitor:presets))))

(import (tuna) (test) (test-browser) (test-runner) (cdp) (cdp page) (options) (web) (design-tokens) (layout) (layout-split) (layout-tabs) (views)
        (buffers) (document) (editing) (echo-area) (minibuffer) (ui)
        (layout-tabs-test panels))

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(define tabs-panel layout-tabs-test/panels:tabs-panel)
(define counter layout-tabs-test/panels:counter)
(define placement layout-tabs-test/panels:placement)

(define scratch (layout:selected-view))

(define (sidebar) (layout-tabs:side-tabs (layout:direction left)))

(define (collapsed?) (and (document:node-attribute (sidebar) 'collapsed #f) #t))

(define (selected) (buffers:name (views:buffer (layout:selected-view))))

(define (shown) (map (lambda (v) (buffers:name (views:buffer v))) (layout:views)))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (one selector) (car (query selector)))

(define (style element property) (test-browser:call (lambda () (element-style element property))))

(define (width element) (rectangle-width (test-browser:call (lambda () (element-box element)))))

(define (pixels text) (string->number (substring text 0 (- (string-length text) 2))))

(define (borders element)
  (+ (pixels (style element "border-left-width")) (pixels (style element "border-right-width"))))

(define (label title) (one (format ".layout-tabs-label[aria-label=\"~a\"]" title)))

(define (keymap-state element)
  (let* ([mark (test-browser:call (lambda () (element-attribute element "data-keymap")))]
         [space (let loop ([i 0]) (cond [(= i (string-length mark)) #f] [(char=? #\space (string-ref mark i)) i] [else (loop (+ i 1))]))])
    (and space (substring mark (+ space 1) (string-length mark)))))

(define (click! element) (test-browser:click! page element))

(define (applied) (test-browser:wait-for-applied page))

(define (start!)
  (layout:select! scratch)
  (let ([tabs (sidebar)])
    (when tabs
      (layout:delete-part! tabs)))
  (layout:display-buffer tabs-panel placement)
  (layout:display-buffer counter placement)
  (applied))

(define (media! . features)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (list->vector (map (lambda (f) (list (cons "name" (car f)) (cons "value" (cdr f)))) features))))))))

(define (box element) (test-browser:call (lambda () (element-box element))))

(define (centre element)
  (let ([r (box element)]) (make-point (+ (rectangle-x r) (/ (rectangle-width r) 2)) (+ (rectangle-y r) (/ (rectangle-height r) 2)))))

(define (sidebar-region) (layout:region-of (layout:part-view (sidebar))))

(define (sidebar-size) (document:node-attribute (sidebar-region) 'size #f))

(define (sidebar-part) (one ".split-child:has(> .layout-region > .tabs)"))

;; The sidebar's region is an island on the screen's frame, with a border.
(define (island) (one ".layout-region:has(> .tabs)"))

;; A divider carries the marks of the part after it, the user's region.
(define (sidebar-divider) (one (format ".split-divider[data-at=\"~a\"]" (document:node-start (layout:region-of scratch)))))

(define (cell) (pixels (style (sidebar-part) "--layout-cell-width")))

(define (near? a b) (< (abs (- a b)) 1))

(test "a sidebar's region is as many columns of the views' font as its size says, strip and panel together; collapsed, its strip alone"
  (start!)
  (let ([part (sidebar-part)] [strip (one ".tabs-strip")] [panel (one ".tabs-panel")])
    (check (near? (width part) (* 30 (cell))))
    (check (< (abs (- (width part) (+ (width strip) (width panel) (borders (island))))) 0.5))
    (check-equal? (style (one ".tabs-panel .view") "font-family") (style panel "font-family"))
    (check (not (equal? (style strip "font-family") (style panel "font-family")))))
  (layout-tabs:set-collapsed! (sidebar) #t)
  (applied)
  (check-equal? '() (query ".tabs-panel"))
  (check (< (abs (- (width (sidebar-part)) (+ (width (one ".tabs-strip")) (borders (island))))) 0.5)))

(test "dragging the sidebar's edge ten columns wider makes its size (columns 40), drawn so"
  (start!)
  (let* ([one-cell (cell)] [at (centre (sidebar-divider))])
    (check-equal? "col-resize" (style (sidebar-divider) "cursor"))
    (test-browser:press-button! page (sidebar-divider))
    (test-browser:move-pointer! page (make-point (+ (point-x at) (* 5 one-cell)) (point-y at)))
    (test-browser:move-pointer! page (make-point (+ (point-x at) (* 10 one-cell)) (point-y at)))
    (test-browser:release-button! page)
    (applied)
    (check-equal? '(columns 40) (sidebar-size))
    (check (near? (width (sidebar-part)) (* 40 one-cell)))))

(test "a collapsed sidebar is drawn as its strip beside a fixed divider, and expanded comes back at the width it had"
  (start!)
  (let ([one-cell (cell)])
    (layout-tabs:set-collapsed! (sidebar) #t)
    (applied)
    (check-equal? '(columns 30) (sidebar-size))
    (check (< (abs (- (width (sidebar-part)) (+ (width (one ".tabs-strip")) (borders (island))))) 0.5))
    (check-equal? "default" (style (sidebar-divider) "cursor"))
    (layout-tabs:set-collapsed! (sidebar) #f)
    (applied)
    (check-equal? '(columns 30) (sidebar-size))
    (check (near? (width (sidebar-part)) (* 30 one-cell)))
    (check-equal? "col-resize" (style (sidebar-divider) "cursor"))))

(test "a click on a tab shows and selects it, and the strip stays"
  (start!)
  (click! (label "Counter"))
  (applied)
  (check-equal? '(" *Counter*" #f) (list (selected) (collapsed?)))
  (check (not (member " *Tabs panel*" (shown))))
  (check-equal? 2 (length (query ".tab"))))

(test "a click on the tab shown collapses the sidebar to its strip, says nothing, and the selection goes back to the view the user was in"
  (start!)
  (click! (label "Counter"))
  (check-equal? '() (test-runner:shown-reports-during (lambda () (click! (label "Counter")) (applied))))
  (check-equal? '("*scratch*" #t) (list (selected) (collapsed?)))
  (check-equal? 2 (length (query ".tab"))))

(test "with shown-tab-click set to focus, a click on the tab shown only selects its view"
  (start!)
  (options:set! layout-tabs:shown-tab-click (layout-tabs:click-action focus))
  (click! (label "Counter"))
  (layout:select! scratch)
  (applied)
  (click! (label "Counter"))
  (check-equal? '(" *Counter*" #f) (list (selected) (collapsed?)))
  (options:unset! layout-tabs:shown-tab-click))

(test "a click on a tab of a collapsed sidebar expands it, showing and selecting that tab"
  (start!)
  (layout-tabs:set-collapsed! (sidebar) #t)
  (applied)
  (check-equal? '() (test-runner:shown-reports-during (lambda () (click! (label "Tabs")) (applied))))
  (check-equal? '(" *Tabs panel*" #f) (list (selected) (collapsed?)))
  (check-equal? 1 (length (query ".tabs-panel"))))

(test "a tab shows the pointer and the hover overlay by views' rule, from its keymap, and the strip around it the arrow and none"
  (start!)
  (let ([tab (one ".tab")] [strip (one ".tabs-strip")])
    (check-equal? '("clickable" "inert") (list (keymap-state tab) (keymap-state strip)))
    (check-equal? '("pointer" "default") (list (style (label "Tabs") "cursor") (style strip "cursor")))
    (test-browser:call (lambda () (element-hover! tab)))
    (check (not (equal? "none" (style tab "background-image"))))))

(test "a click on the counter's button in the shown panel runs its command, and leaves the selected view as it was"
  (start!)
  (click! (label "Counter"))
  (layout:select! scratch)
  (applied)
  (click! (one ".tabs-panel .ui-button"))
  (check-equal? 1 (document:node-attribute (document:token (buffers:document counter) 1) 'count 0))
  (check-equal? "*scratch*" (selected)))

(define (selected-tab) (one ".tab:has(> [aria-selected=\"true\"])"))

(define (other-tab) (one ".tab:has(> [aria-selected=\"false\"])"))

(test "the selected tab is told by more than colour, its colours follow the colour scheme, and nothing in the strip moves under reduced motion"
  (start!)
  (click! (label "Counter"))
  (layout:select! scratch)
  (applied)
  (let ([light (list (style (one ".tabs-strip") "background-color") (style (selected-tab) "background-color"))])
    (check (not (equal? (style (selected-tab) "box-shadow") (style (other-tab) "box-shadow"))))
    (media! (cons "prefers-color-scheme" "dark"))
    (check (not (equal? light (list (style (one ".tabs-strip") "background-color") (style (selected-tab) "background-color"))))))
  (media! (cons "prefers-reduced-motion" "reduce"))
  (check-equal? '(("0s" "none") ("0s" "none"))
                (map (lambda (e) (list (style e "transition-duration") (style e "animation-name"))) (list (selected-tab) (one ".tabs-strip"))))
  (media! (cons "forced-colors" "active"))
  (check-equal? '("solid" "none") (list (style (selected-tab) "outline-style") (style (other-tab) "outline-style")))
  (media! (cons "forced-colors" "none") (cons "prefers-color-scheme" "light") (cons "prefers-reduced-motion" "no-preference")))

(test "a click on a row of the tabs panel shows and selects that tab"
  (start!)
  (layout:select! (layout:find-view tabs-panel))
  (applied)
  (click! (cadr (query ".tabs-panel .ui-list-row")))
  (applied)
  (check-equal? " *Counter*" (selected)))

(test "a panel whose plugin is turned off keeps its tab, which draws its buffer, and the plugin turned on again fills it as before"
  (start!)
  (click! (label "Counter"))
  (applied)
  (check-equal? '() (test-runner:shown-reports-during
                      (lambda ()
                        (unload-owner! (module-owner '(layout-tabs-test panels)))
                        (applied))))
  (check-equal? 2 (length (query ".tab")))
  (check-equal? 1 (length (query ".tabs-panel .view")))
  (load-module! '(layout-tabs-test panels))
  (applied)
  (check-equal? 1 (length (query ".tabs-panel .ui-button"))))

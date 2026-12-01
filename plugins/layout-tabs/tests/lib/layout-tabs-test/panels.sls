#!tuna
(import (tuna) (layout) (layout-tabs) (buffers) (document) (views) (commands) (options) (modes) (ui))

(define placement
  (layout-tabs:display-in-side-tabs (layout:direction left) 50 '(columns 30) '((unsplittable . #t) (dedicated . #t))
    `((strip . ,(layout-tabs:strip left)) (labels . ,(layout-tabs:labels icon)) (collapsible . #t))))

(define (%panel! name title icon content)
  (let ([b (or (buffers:find name) (buffers:make name content))])
    (modes:set-major-mode modes:special b)
    (buffers:with-buffer b (options:set-local! layout:view-title title layout-tabs:icon icon))
    b))

(define (%sidebar-tabs)
  (let ([tabs (layout-tabs:side-tabs (layout:direction left) 50)])
    (if tabs (layout-tabs:tabs tabs) '())))

(define tabs-panel (%panel! " *Tabs panel*" "Tabs" 'tabs (ui:list '())))

(define (%list-node) (document:token (buffers:document tabs-panel) 0))

(define (%choose-tab i)
  (let ([tabs (%sidebar-tabs)])
    (when (< i (length tabs))
      (layout:select! (layout:part-view (list-ref tabs i))))))

(define %listed #f)

;; The rows follow the sidebar's tabs, which any command may change, so
;; they are brought up to date before each screen is drawn.
(define (%list-tabs! ended)
  (let ([titles (map layout:part-title (%sidebar-tabs))])
    (unless (equal? titles %listed)
      (set! %listed titles)
      (ui:set-rows! tabs-panel (%list-node) (length titles) (lambda (i) (ui:label (list-ref titles i))) %choose-tab)))
  (ended))

(define (%counter-content n) (list (add `((count . ,n)) "Add") (string-append " " (number->string n) "\n")))

;; The count is the button's, so it is the buffer's and outlives a reload.
(commands:define-command (add-one [button (ui:pushed-button)])
  "Adds one to the counter panel's count."
  (let ([n (+ 1 (document:node-attribute button 'count 0))] [end (document:length (buffers:document counter))])
    (buffers:replace! counter 1 (- end 1) (apply document:from-datum (%counter-content n)))))

(ui:define-button add add-one)

(define counter (%panel! " *Counter*" "Counter" 'counter (apply buffers:text '() (%counter-content 0))))

(commands:define-command (show-tabs-panel)
  "Shows the tabs panel in the left sidebar and selects it."
  (layout:select! (layout:display-buffer tabs-panel placement)))

(commands:define-command (show-counter)
  "Shows the counter panel in the left sidebar and selects it."
  (layout:select! (layout:display-buffer counter placement)))

(advice-add! batch-ended %list-tabs!)

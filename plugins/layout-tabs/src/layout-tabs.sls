#!tuna
(import (layout) (layout-split) (buffers) (document) (views) (keys) (commands) (options) (web) (haml) (tables))

(define-enumeration strip (up down left right none) strips)

(define-enumeration labels (title icon both) label-sets)

(define-enumeration click-action (toggle focus) click-actions)

(options:define-option shown-tab-click (click-action toggle)
  (lambda (v) (and (symbol? v) (enum-set-member? v (enum-set-universe (click-actions)))))
  "What a click on the tab a collapsible tabs container shows does: toggle collapses the container, focus selects the tab's view.")

(options:define-option icon #f (lambda (v) (or (not v) (symbol? v)))
  "A view's icon, read in the view, for the tabs whose part names none; a stylesheet draws each name.")

(module %internals
  (parts tabs-node? holding-tabs holds-locked? same-part? holds? leads-to-locked? place-attribute? wrapped)

  (define (parts node)
    (let ([acc '()])
      (document:for-each-child node (fx+ (document:node-start node) 1) (fx- (document:node-end node) 1)
        (lambda (c at) (when (document:node? c) (set! acc (cons c acc)))))
      (reverse acc)))

  (define (tabs-node? node kind)
    (and node (not (document:atom? node)) (eq? (document:node-kind node) kind)))

  (define (holding-tabs p kind)
    (let ([doc (buffers:document layout:buffer)])
      (let climb ([child (let ([t (document:token doc p)]) (and (document:node? t) t))]
                  [n (document:enclosing doc p)])
        (cond
          [(not n) (values #f #f)]
          [(tabs-node? n kind) (values (and child n) child)]
          [else (climb n (document:enclosing doc (document:node-start n)))]))))

  (define (holds-locked? node)
    (or (layout:locked? node)
        (and (not (document:atom? node)) (exists holds-locked? (parts node)))))

  (define (same-part? a b) (fx= (document:node-start a) (document:node-start b)))

  (define (holds? part node)
    (and (fx<= (document:node-start part) (document:node-start node))
         (fx<= (document:node-end node) (document:node-end part))))

  (define (leads-to-locked? node) (layout:locked? (layout:view-node (layout:part-view node))))

  ;; What a view atom says of itself stays with it; the rest describes its
  ;; place, which the tabs container wrapping it takes.
  (define (place-attribute? a) (not (memq (car a) '(view buffer title icon))))

  (define (wrapped make atom tabs)
    (let* ([d (car (document:datums (document:slice (buffers:document layout:buffer)
                                                    (document:node-start atom) (document:node-end atom))))]
           [attributes (vector-ref d 1)])
      (apply make (filter place-attribute? attributes) (vector 'views:view (remp place-attribute? attributes)) tabs))))

(import %internals)

(define (%strip node)
  (let ([s (document:node-attribute node 'strip 'up)])
    (if (and (symbol? s) (enum-set-member? s (enum-set-universe (strips)))) s 'up)))

(define (%labels node)
  (let ([s (document:node-attribute node 'labels 'title)])
    (if (and (symbol? s) (enum-set-member? s (enum-set-universe (label-sets)))) s 'title)))

(define (%collapsible? node) (and (document:node-attribute node 'collapsible #f) #t))

(define (%collapsed? node) (and (%collapsible? node) (document:node-attribute node 'collapsed #f) #t))

(define (%shown node children focused)
  (if (%collapsed? node) '() (list (or focused (car children)))))

(define (%reveal node child) (layout:set-part-attribute! node 'collapsed #f))

(tables:define-table keymap "The keymap of the tabs in a tabs container's strip.")

(tables:define-table close-keymap "The keymap of a tab's close button.")

(tables:define-table strip-keymap "The keymap of a tabs container's strip, where a click on no tab does nothing.")

(define (%icon-of child)
  (let ([i (document:node-attribute child 'icon #f)])
    (if (symbol? i) i (views:with-view (layout:part-view child) (icon)))))

(define (%initial title)
  (let ([c (find (lambda (c) (or (char-alphabetic? c) (char-numeric? c))) (string->list title))])
    (if c (string (char-upcase c)) "")))

;; A tab is drawn as two buttons side by side, since a button may not
;; hold another; the tab's element carries its child's marks, so a click
;; on either names the child. A tablist may own only tabs, so the close
;; button is hidden from assistive technology, which closes a tab by its
;; key instead. A strip of icons has no room for one.
(define (%draw-tab c selected? labels)
  (let ([title (layout:part-title c)] [icon-name (%icon-of c)])
    (haml (:div.tab ([data-at (document:node-start c)] [data-to (document:node-end c)]
                     [data-keymap (views:keymap-mark keymap)])
            (:button.layout-tabs-label ([type "button"] [role "tab"] [tabindex "-1"] [aria-selected (if selected? "true" "false")]
                                        [aria-label title] [title title])
              (if (eq? labels 'title)
                  (list)
                  (list (haml (:span.layout-tabs-icon ([aria-hidden "true"] [data-icon (and icon-name (symbol->string icon-name))]
                                                       [data-initial (%initial title)])))))
              (if (eq? labels 'icon)
                  (list)
                  (list (haml (:span.layout-tabs-title ([data-label title]) title)))))
            (if (eq? labels 'icon)
                (list)
                (list (haml (:button.layout-tabs-close ([type "button"] [tabindex "-1"] [aria-hidden "true"]
                                                        [data-keymap (views:keymap-mark close-keymap)])
                              "×"))))))))

;; Source order follows the screen's, so a strip below or right of the
;; panel comes after it.
(define (%draw-tabs node children focused draw-child client)
  (let* ([strip (%strip node)] [labels (%labels node)] [collapsed? (%collapsed? node)]
         [shown (let ([s (%shown node children (and focused (find (lambda (c) (same-part? c focused)) children)))])
                  (and (pair? s) (car s)))]
         [strip-element
          (if (eq? strip 'none)
              (list)
              (list (haml (:div.tabs-strip ([role "tablist"] [aria-orientation (and (memq strip '(left right)) "vertical")]
                                            [data-keymap (views:keymap-mark strip-keymap)])
                            (map (lambda (c) (%draw-tab c (and shown (same-part? c shown)) labels)) children)))))]
         [panel
          (if (not shown)
              (list)
              (list (haml (:div.tabs-panel ([role "tabpanel"] [aria-label (layout:part-title shown)])
                            (draw-child shown)))))])
    (haml (:div.tabs ([class (layout:part-class node)] [data-strip (symbol->string strip)] [data-labels (symbol->string labels)]
                      [data-collapsed (and collapsed? "")])
            (if (memq strip '(down right)) (append panel strip-element) (append strip-element panel))))))

(layout:define-container container
  (draw %draw-tabs)
  (shown %shown)
  (reveal %reveal))

(define (%kind) (buffers:kind-name (buffers:constructor-kind container)))

(define (%tabs? node) (tabs-node? node (%kind)))

(define (%view-tabs view)
  (let ([atom (layout:view-node view)])
    (if atom (holding-tabs (document:node-start atom) (%kind)) (values #f #f))))

(define (%view-datum view b)
  (vector 'views:view (list (cons 'view (views:id view)) (cons 'buffer (buffers:name b)))))

(define (add-tab! view b)
  (unless (views:view? view)
    (assertion-violation 'layout-tabs:add-tab! "not a view" view))
  (unless (buffers:buffer? b)
    (assertion-violation 'layout-tabs:add-tab! "not a buffer" b))
  (let ([atom (layout:view-node view)])
    (unless atom
      (assertion-violation 'layout-tabs:add-tab! "not a view in the layout" view))
    (when (layout:locked? atom)
      (assertion-violation 'layout-tabs:add-tab! "a locked view" view))
    (let* ([new (views:make b)] [new-datum (%view-datum new b)])
      (let-values ([(tabs tab) (%view-tabs view)])
        (if tabs
            (let ([at (document:node-end tab)])
              (buffers:replace! layout:buffer at at new-datum))
            (buffers:replace! layout:buffer (document:node-start atom) (document:node-end atom)
              (wrapped container atom (list new-datum)))))
      new)))

(define (%selected-tabs who)
  (let-values ([(tabs tab) (%view-tabs (layout:selected-view))])
    (unless tabs
      (error who "the selected view is in no tabs"))
    (values tabs tab)))

(define (%switch-tab! who n sign)
  (unless (and (integer? n) (exact? n))
    (assertion-violation who "not an exact integer" n))
  (let-values ([(tabs tab) (%selected-tabs who)])
    (let* ([stops (filter (lambda (c) (or (same-part? c tab) (not (leads-to-locked? c)))) (parts tabs))]
           [k (let loop ([cs stops] [k 0]) (if (same-part? (car cs) tab) k (loop (cdr cs) (fx+ k 1))))])
      (layout:select! (layout:part-view (list-ref stops (mod (+ k (* sign n)) (length stops))))))))

;; Unlike other display actions this one selects: a tabs container shows
;; the tab holding the view selected last, so an unselected new tab would
;; not be on screen.
(define (display-in-new-tab b)
  (unless (buffers:buffer? b)
    (assertion-violation 'layout-tabs:display-in-new-tab "not a buffer" b))
  (let* ([selected (layout:selected-view)] [atom (layout:view-node selected)])
    (and atom (not (layout:locked? atom))
         (let ([region (%tab-region selected)])
           (and (layout:allows-splitting? region) (not (layout:dedicated? region))))
         (let ([new (add-tab! selected b)])
           (layout:select! new)
           new))))

;; The new tab goes beside the view's in the tabs around it, so it is
;; those tabs' region that must take a view.
(define (%tab-region view)
  (let-values ([(tabs tab) (%view-tabs view)])
    (layout:region-of (or tabs (layout:view-node view)))))

(commands:define-command (new-tab)
  "Adds a tab after the selected view's tab, showing its buffer as the selected view does, and selects it."
  (let ([a (layout:view-node (layout:selected-view))])
    (unless (and a (not (layout:locked? a)))
      (error 'layout-tabs:new-tab "a locked part"))
    (unless (layout:allows-splitting? (%tab-region (layout:selected-view)))
      (error 'layout-tabs:new-tab "cannot split here")))
  (unless (views:buffer (layout:selected-view))
    (error 'layout-tabs:new-tab "the view shows no buffer"))
  (let* ([v (layout:selected-view)] [new (add-tab! v (views:buffer v))])
    (views:copy-state! v new)
    (layout:select! new)))

(commands:define-command (close-tab)
  "Deletes the tab holding the selected view, with every part in it."
  (let-values ([(tabs tab) (%selected-tabs 'layout-tabs:close-tab)])
    (let ([refusal (layout:deletion-refusal tab)])
      (when refusal
        (error 'layout-tabs:close-tab refusal)))
    (layout:delete-part! tab)))

;; A lock binds the user's commands, so a tab holding a locked part stays.
;; Tabs outside the selected view's region are persistent for it, and its
;; region's window history could not bring them back.
(commands:define-command (close-other-tabs)
  "Deletes every tab but the selected view's, in the innermost tabs that hold it, inside its region, except tabs holding a locked part."
  (let loop ()
    (let-values ([(tabs tab) (%selected-tabs 'layout-tabs:close-other-tabs)])
      (unless (fx< (document:node-start (layout:region-of (layout:selected-view))) (document:node-start tabs))
        (error 'layout-tabs:close-other-tabs "the selected view is in no tabs inside its region"))
      (let ([other (find (lambda (c) (not (or (same-part? c tab) (holds-locked? c)))) (parts tabs))])
        (when other
          (layout:delete-part! other)
          (loop))))))

(commands:define-command (next-tab [n (commands:prefix-number)])
  "Selects the view the focused children lead to in the tab n after the selected view's tab, cyclically."
  (%switch-tab! 'layout-tabs:next-tab n 1))

(commands:define-command (previous-tab [n (commands:prefix-number)])
  "Selects the view the focused children lead to in the tab n before the selected view's tab, cyclically."
  (%switch-tab! 'layout-tabs:previous-tab n -1))

(tables:define-table switch-keymap "Keys that go on selecting tabs after C-x t o or C-x t O.")

;; The view selected last in a tab is the one its focused children lead
;; to, so selecting the tab's part-view returns the user to where they were.
(commands:define-command (recent-tab [n (commands:prefix-number)])
  "Selects the view the focused children lead to in the tab used n-th most recently before the selected view's tab."
  (unless (and (integer? n) (exact? n) (> n 0))
    (assertion-violation 'layout-tabs:recent-tab "not a positive exact integer" n))
  (let-values ([(tabs tab) (%selected-tabs 'layout-tabs:recent-tab)])
    (let* ([others (remp (lambda (c) (same-part? c tab)) (parts tabs))]
           [used (fold-left
                   (lambda (acc v)
                     (let* ([atom (layout:view-node v)]
                            [holding (and atom (find (lambda (c) (holds? c atom)) others))])
                       (if (and holding (not (memq holding acc))) (cons holding acc) acc)))
                   '() (layout:selection-order))]
           [stops (remp leads-to-locked? (reverse used))])
      (when (> n (length stops))
        (error 'layout-tabs:recent-tab "no more recent tabs"))
      (layout:select! (layout:part-view (list-ref stops (- n 1)))))))

(define (%shown-tab tabs)
  (let ([shown (filter values (map layout:view-node (layout:views)))])
    (find (lambda (c) (exists (lambda (a) (holds? c a)) shown)) (parts tabs))))

(define (tabs node)
  (unless (%tabs? node)
    (assertion-violation 'layout-tabs:tabs "not a tabs container" node))
  (parts node))

(define (set-collapsed! node collapsed?)
  (unless (%tabs? node)
    (assertion-violation 'layout-tabs:set-collapsed! "not a tabs container" node))
  (unless (boolean? collapsed?)
    (assertion-violation 'layout-tabs:set-collapsed! "not a boolean" collapsed?))
  (unless (%collapsible? node)
    (assertion-violation 'layout-tabs:set-collapsed! "not a collapsible tabs container" node))
  (layout:set-part-attribute! node 'collapsed collapsed?))

(commands:define-command (mouse-select-tab [event (keys:command-event)])
  "Selects the view the focused children lead to in the tab clicked, unless it is locked; a click on the tab a collapsible container shows collapses it, by layout-tabs:shown-tab-click."
  (let-values ([(tabs tab) (layout:pressed-part event container)])
    (when tab
      (let ([target (layout:part-view tab)])
        (cond
          [(and (%collapsible? tabs) (not (%collapsed? tabs)) (eq? (shown-tab-click) (click-action toggle))
                (same-part? tab (%shown-tab tabs)))
           (set-collapsed! tabs #t)]
          [(not (layout:locked? (layout:view-node target))) (layout:select! target)])))))

;; A lock binds the user's commands, so a tab holding a locked part stays.
(commands:define-command (mouse-close-tab [event (keys:command-event)])
  "Deletes the tab clicked, with every part in it, unless it holds a locked part."
  (let-values ([(tabs tab) (layout:pressed-part event container)])
    (when (and tab (not (holds-locked? tab)))
      (layout:delete-part! tab))))

(commands:define-command (collapse)
  "Collapses the innermost collapsible tabs container holding the selected view to its strip."
  (let ([atom (layout:view-node (layout:selected-view))])
    (let climb ([p (and atom (document:node-start atom))])
      (let-values ([(tabs tab) (if p (holding-tabs p (%kind)) (values #f #f))])
        (cond
          [(not tabs) (error 'layout-tabs:collapse "the selected view is in no collapsible tabs")]
          [(%collapsible? tabs) (set-collapsed! tabs #t)]
          [else (climb (document:node-start tabs))])))))

(define (%check-side who side)
  (unless (enum-set-member? side (enum-set-universe (layout:directions)))
    (assertion-violation who "not a direction" side)))

(define (%check-depth who depth)
  (unless (real? depth)
    (assertion-violation who "not a real number" depth)))

(define (%region-tabs n)
  (and (not (document:atom? n))
       (eq? (document:node-kind n) (buffers:kind-name (buffers:constructor-kind layout:region)))
       (let ([part (car (parts n))]) (and (%tabs? part) part))))

(define (%side-tabs side depth)
  (exists (lambda (n)
            (and (or (not depth) (let ([d (document:node-attribute n 'depth #f)]) (and (real? d) (= d depth))))
                 (%region-tabs n)))
          (layout-split:parts-at-side side)))

(define side-tabs
  (case-lambda
    [(side) (%check-side 'layout-tabs:side-tabs side) (%side-tabs side #f)]
    [(side depth)
     (%check-side 'layout-tabs:side-tabs side)
     (%check-depth 'layout-tabs:side-tabs depth)
     (%side-tabs side depth)]))

(define (%found-side-tabs who side depth)
  (%check-side who side)
  (or (%side-tabs side depth) (error who "no tabs at that side")))

(define toggle-side!
  (case-lambda
    [(side) (%toggle-side! 'layout-tabs:toggle-side! (%found-side-tabs 'layout-tabs:toggle-side! side #f))]
    [(side depth)
     (%check-depth 'layout-tabs:toggle-side! depth)
     (%toggle-side! 'layout-tabs:toggle-side! (%found-side-tabs 'layout-tabs:toggle-side! side depth))]))

(define (%toggle-side! who tabs)
  (unless (%collapsible? tabs)
    (error who "the tabs at that side do not collapse"))
  (set-collapsed! tabs (not (%collapsed? tabs))))

(define focus-side!
  (case-lambda
    [(side) (%focus-side! (%found-side-tabs 'layout-tabs:focus-side! side #f))]
    [(side depth)
     (%check-depth 'layout-tabs:focus-side! depth)
     (%focus-side! (%found-side-tabs 'layout-tabs:focus-side! side depth))]))

;; Taking the selection off the tabs is what a selected view leaving
;; does, so the user returns to the view they worked in before.
(define (%focus-side! tabs)
  (let ([atom (layout:view-node (layout:selected-view))])
    (if (and atom (holds? tabs atom))
        (layout:deselect! (layout:selected-view))
        (layout:select! (layout:part-view tabs)))))

(define (%placed-tabs)
  (apply append (map (lambda (side) (filter values (map %region-tabs (layout-split:parts-at-side side))))
                     (enum-set->list (enum-set-universe (layout:directions))))))

;; Each change replaces the part, which moves the parts after it, so each
;; is found again.
(define (%change-each! choose change!)
  (let loop ()
    (let ([n (find choose (%placed-tabs))])
      (when n
        (change! n)
        (loop)))))

(define (%collapsed-by-all? n) (eq? (document:node-attribute n 'collapsed #f) 'all))

;; The containers the last collapse of every container collapsed say so
;; in their own collapsed attribute, so the layout saves which to restore.
(commands:define-command (toggle-all)
  "Collapses every expanded collapsible tabs container placed at a side; when none is expanded, expands the ones the last such collapse collapsed."
  (if (exists (lambda (n) (and (%collapsible? n) (not (%collapsed? n)))) (%placed-tabs))
      (begin
        (%change-each! %collapsed-by-all? (lambda (n) (layout:set-part-attribute! n 'collapsed #t)))
        (%change-each! (lambda (n) (and (%collapsible? n) (not (%collapsed? n))))
                       (lambda (n) (layout:set-part-attribute! n 'collapsed 'all))))
      (begin
        (unless (exists %collapsed-by-all? (%placed-tabs))
          (error 'layout-tabs:toggle-all "no collapsed tabs to restore"))
        (%change-each! %collapsed-by-all? (lambda (n) (layout:set-part-attribute! n 'collapsed #f))))))

(define (%check-side-attributes who attributes)
  (unless (and (list? attributes) (for-all (lambda (p) (and (pair? p) (symbol? (car p)))) attributes))
    (assertion-violation who "not an association list of attributes" attributes))
  (for-each
    (lambda (p)
      (let ([v (cdr p)])
        (case (car p)
          [(title icon) (assertion-violation who "an attribute of a tab, which its view gives" (car p))]
          [(view buffer depth size) (assertion-violation who "an attribute of the sidebar's region" (car p))]
          [(strip) (unless (and (symbol? v) (enum-set-member? v (enum-set-universe (strips))))
                     (assertion-violation who "not a strip" v))]
          [(labels) (unless (and (symbol? v) (enum-set-member? v (enum-set-universe (label-sets))))
                      (assertion-violation who "not labels" v))]
          [(collapsible collapsed) (unless (boolean? v)
                                     (assertion-violation who "not a boolean" v))]
          [else (assertion-violation who "not an attribute of a sidebar's tabs" (car p))])))
    attributes))

(define (%append-tab! tabs b)
  (let ([new (views:make b)])
    (let ([at (document:node-end (car (reverse (parts tabs))))])
      (buffers:replace! layout:buffer at at (%view-datum new b)))
    new))

(define (%wrap-placed! view attributes)
  (let ([atom (layout:view-node view)])
    (buffers:replace! layout:buffer (document:node-start atom) (document:node-end atom)
      (container attributes (car (document:datums (document:slice (buffers:document layout:buffer)
                                                                  (document:node-start atom) (document:node-end atom))))))
    view))

(define display-in-side-tabs
  (case-lambda
    [(side depth size) (display-in-side-tabs side depth size '((unsplittable . #t)) '())]
    [(side depth size rules) (display-in-side-tabs side depth size rules '())]
    [(side depth size rules attributes)
     (unless (or (layout-split:counted-size? size) (and (real? size) (exact? size) (< 0 size) (<= size 1)))
       (assertion-violation 'layout-tabs:display-in-side-tabs "not a fraction, (columns n) or (lines n)" size))
     (let ([place (layout-split:display-at-side side depth size rules)])
       (%check-side-attributes 'layout-tabs:display-in-side-tabs attributes)
       (lambda (b)
         (unless (buffers:buffer? b)
           (assertion-violation 'layout-tabs:display-in-side-tabs "not a buffer" b))
         (or (layout:find-view b)
             (let ([tabs (%side-tabs side depth)])
               (if tabs (%append-tab! tabs b) (%wrap-placed! (place b) attributes))))))]))

(commands:define-command (wrap-in-tabs)
  "Wraps the selected part in tabs."
  (layout:wrap! (lambda (parts) (apply container '() parts))))

(keys:bind! keys:global "C-x t 2" new-tab)
(keys:bind! keys:global "C-x t 0" close-tab)
(keys:bind! keys:global "C-x t 1" close-other-tabs)
(keys:bind! keys:global "C-x t o" next-tab)
(keys:bind! keys:global "C-x t O" previous-tab)
(keys:bind! switch-keymap "o" next-tab)
(keys:bind! switch-keymap "O" previous-tab)
(tables:set! keys:repeat-keymaps switch-keymap)
(keys:bind! keymap "<down-mouse-1>" mouse-select-tab)
(keys:bind! keymap "<mouse-1>" keys:ignore)
(keys:bind! keymap "<mouse-2>" mouse-close-tab)
(keys:bind! close-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! close-keymap "<mouse-1>" mouse-close-tab)
(keys:bind! strip-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! strip-keymap "<mouse-1>" keys:ignore)
(keys:bind! layout:part-mode-keymap "w t" wrap-in-tabs)
(tables:set! web:stylesheets 'layout-tabs "layout-tabs/layout-tabs.css")

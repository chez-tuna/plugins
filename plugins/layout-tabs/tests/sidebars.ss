(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (layout-tabs) (views) (buffers) (document) (commands)
        (keys) (options) (echo-area)
        (layout-tabs-test parts) (layout-tabs-test panels))

(define atom layout-tabs-test/parts:atom)
(define outline layout-tabs-test/parts:outline)
(define name-of layout-tabs-test/parts:name-of)

(define left (layout:direction left))
(define right (layout:direction right))
(define down (layout:direction down))

(define tabs-panel layout-tabs-test/panels:tabs-panel)
(define counter layout-tabs-test/panels:counter)
(define placement layout-tabs-test/panels:placement)

(define (named name) (or (buffers:find name) (buffers:make name (string-append name "\n"))))

(define scratch #f)

(define (selected) (name-of (layout:selected-view)))

(define (shown) (map name-of (layout:views)))

(define (sidebar) (layout-tabs:side-tabs left))

(define (attribute key) (document:node-attribute (sidebar) key #f))

(define (sidebar-region) (layout:region-of (layout:part-view (sidebar))))

(define (region-attribute key) (document:node-attribute (sidebar-region) key #f))

(define children-of layout-tabs:tabs)

(define (datum-of node)
  (car (document:datums (document:slice (buffers:document layout:buffer) (document:node-start node) (document:node-end node)))))

(define (tab-names) (map (lambda (c) (name-of (layout:part-view c))) (children-of (sidebar))))

(define (keymap-state element)
  (let* ([mark (test-user:element-attribute element "data-keymap")]
         [space (let loop ([i 0]) (cond [(= i (string-length mark)) #f] [(char=? #\space (string-ref mark i)) i] [else (loop (+ i 1))]))])
    (and space (substring mark (+ space 1) (string-length mark)))))

(define (start!)
  (set! scratch (views:make (named "*scratch*")))
  (layout-tabs-test/parts:set-parts! (atom scratch))
  (layout:select! scratch))

(define (panels!)
  (start!)
  (layout:display-buffer tabs-panel placement)
  (layout:display-buffer counter placement))

(define (view-of b) (layout:find-view b))

(define (collapsed?) (and (attribute 'collapsed) #t))

(define (bind! key command) (keys:bind! keys:global key command))

(commands:define-command (toggle-left)
  "Collapses or expands the left sidebar."
  (layout-tabs:toggle-side! left))

(commands:define-command (focus-left)
  "Selects the left sidebar, or leaves it."
  (layout-tabs:focus-side! left))

(bind! "C-c t c" layout-tabs:collapse)
(bind! "C-c t a" layout-tabs:toggle-all)
(bind! "C-c t l" toggle-left)
(bind! "C-c t f" focus-left)
(bind! "C-c p t" layout-tabs-test/panels:show-tabs-panel)
(bind! "C-c p c" layout-tabs-test/panels:show-counter)

(define (outline-of-sidebar) (layout-tabs-test/parts:outline-of (datum-of (sidebar))))

(define (refusals-on keys) (test-runner:shown-reports-during (lambda () (test-user:press! keys))))

(test "a display in side tabs with no tabs there makes a tabs container placed at the side, holding one tab, and selects nothing"
  (start!)
  (let ([v (layout:display-buffer tabs-panel placement)])
    (check (eq? v (view-of tabs-panel)))
    (check-equal? '(layout:region (layout-split:container (layout:region (layout-tabs:container " *Tabs panel*")) (layout:region "*scratch*"))) (outline))
    (check-equal? (list 50 '(columns 30) #t #t) (map region-attribute '(depth size unsplittable dedicated)))
    (check-equal? (list 'left 'icon #t) (map attribute '(strip labels collapsible)))
    (check-equal? '((view buffer)) (map (lambda (c) (map car (vector-ref (datum-of c) 1))) (children-of (sidebar))))
    (check-equal? "*scratch*" (selected))))

(test "a second buffer goes in a tab after the last, the container as it was; a buffer shown already is shown again where it is"
  (panels!)
  (check-equal? '(" *Tabs panel*" " *Counter*") (tab-names))
  (check-equal? (list 50 '(columns 30) 'left 'icon #t) (append (map region-attribute '(depth size)) (map attribute '(strip labels collapsible))))
  (let ([v (view-of tabs-panel)])
    (check (eq? v (layout:display-buffer tabs-panel placement)))
    (check-equal? '(" *Tabs panel*" " *Counter*") (tab-names)))
  (check-equal? "*scratch*" (selected)))

(test "a panel's tab is titled by the layout:view-title its buffer sets, and shows the icon its buffer's layout-tabs:icon names"
  (panels!)
  (check-equal? '("Tabs" "Counter") (map layout:part-title (children-of (sidebar))))
  (test-user:settle)
  (check-equal? '(("tabs" "T" "true") ("counter" "C" "true"))
                (map (lambda (e) (map (lambda (a) (test-user:element-attribute e a)) '("data-icon" "data-initial" "aria-hidden")))
                     (test-user:elements (test-user:screen) "layout-tabs-icon")))
  (layout:set-part-attribute! (car (children-of (sidebar))) 'icon 'list)
  (test-user:settle)
  (check-equal? "list" (test-user:element-attribute (car (test-user:elements (test-user:screen) "layout-tabs-icon")) "data-icon")))

(test "a tab of icons carries its title as aria-label and tooltip and draws no close button; its strip is inert and its tabs clickable"
  (panels!)
  (test-user:settle)
  (let ([sxml (test-user:screen)])
    (check-equal? '(("tab" "Tabs" "Tabs") ("tab" "Counter" "Counter"))
                  (map (lambda (e) (map (lambda (a) (test-user:element-attribute e a)) '("role" "aria-label" "title")))
                       (test-user:elements sxml "layout-tabs-label")))
    (check-equal? '(() ()) (list (test-user:elements sxml "layout-tabs-close") (test-user:elements sxml "layout-tabs-title")))
    (let ([strip (car (test-user:elements sxml "tabs-strip"))])
      (check-equal? '("inert" "vertical") (list (keymap-state strip) (test-user:element-attribute strip "aria-orientation"))))
    (check-equal? '("clickable" "clickable") (map keymap-state (test-user:elements sxml "tab")))))

(test "a click on a collapsed container's strip, off its tabs, does nothing"
  (panels!)
  (layout-tabs:set-collapsed! (sidebar) #t)
  (test-user:settle)
  (test-user:click-element! (car (test-user:elements (test-user:screen) "tabs-strip")))
  (check-equal? '("*scratch*" #t) (list (selected) (collapsed?))))

(define (tabs-with . attributes)
  (let ([a (views:make (named "a"))] [b (views:make (named "b"))])
    (layout-tabs-test/parts:set-parts! (layout-tabs:container attributes (atom a) (atom b)))
    (layout:select! a)
    (test-user:settle)
    (let ([tabs (car (test-user:elements (test-user:screen) "tabs"))])
      (list (test-user:element-attribute tabs "data-strip")
            (filter (lambda (role) (member role '("tablist" "tabpanel")))
                    (map (lambda (e) (test-user:element-attribute e "role")) (test-user:elements-with tabs "role")))))))

(test "the strip sits where strip says, before the panel above it or left of it and after it below or right of it, or nowhere"
  (check-equal? '(("up" ("tablist" "tabpanel")) ("down" ("tabpanel" "tablist")) ("left" ("tablist" "tabpanel"))
                  ("right" ("tabpanel" "tablist")) ("none" ("tabpanel")))
                (map (lambda (s) (tabs-with (cons 'strip s))) (list (layout-tabs:strip up) (layout-tabs:strip down) (layout-tabs:strip left)
                                                                     (layout-tabs:strip right) (layout-tabs:strip none))))
  (check-equal? '("up" ("tablist" "tabpanel")) (tabs-with '(strip . sideways))))

(test "a collapsed container draws its strip alone and shows no tab, and collapsing it moves the selection to the view the user was in"
  (panels!)
  (layout:select! (view-of counter))
  (test-user:press! "C-c t c")
  (check-equal? '(#t "*scratch*" ("*scratch*")) (list (collapsed?) (selected) (shown)))
  (test-user:settle)
  (let ([sxml (test-user:screen)])
    (check-equal? '(() ("false" "false"))
                  (list (test-user:elements sxml "tabs-panel")
                        (map (lambda (e) (test-user:element-attribute e "aria-selected")) (test-user:elements sxml "layout-tabs-label"))))
    (check-equal? "" (test-user:element-attribute (car (test-user:elements sxml "tabs")) "data-collapsed")))
  (check-equal? '((layout-tabs:collapse "the selected view is in no collapsible tabs")) (refusals-on "C-c t c")))

(test "selecting a view a collapsed sidebar hides expands it: layout:select!, a Super move, the part mode, and a display selected in the same command"
  (panels!)
  (layout:select! (view-of counter))
  (layout:select! scratch)
  (layout-tabs:set-collapsed! (sidebar) #t)
  (layout:select! (view-of tabs-panel))
  (check-equal? '(#f " *Tabs panel*") (list (collapsed?) (selected)))
  (layout:select! scratch)
  (layout-tabs:set-collapsed! (sidebar) #t)
  (test-user:press! "s-<left>")
  (check-equal? '(#f " *Tabs panel*") (list (collapsed?) (selected)))
  (layout:select! scratch)
  (layout-tabs:set-collapsed! (sidebar) #t)
  (test-user:press! "C-x w w i j")
  (check-equal? '(#f " *Tabs panel*") (list (collapsed?) (selected)))
  (test-user:press! "RET")
  (start!)
  (layout:display-buffer tabs-panel placement)
  (layout-tabs:set-collapsed! (sidebar) #t)
  (test-user:press! "C-c p c")
  (check-equal? '(#f " *Counter*" (" *Tabs panel*" " *Counter*")) (list (collapsed?) (selected) (tab-names))))

(test "toggle-side! collapses the tabs at a side or expands them, and says when there are none or they do not collapse"
  (panels!)
  (test-user:press! "C-c t l")
  (check (collapsed?))
  (test-user:press! "C-c t l")
  (check (not (collapsed?)))
  (layout:set-part-attribute! (sidebar) 'collapsible #f)
  (check-equal? '((layout-tabs:toggle-side! "the tabs at that side do not collapse")) (refusals-on "C-c t l"))
  (start!)
  (check-equal? '((layout-tabs:toggle-side! "no tabs at that side")) (refusals-on "C-c t l"))
  (check-raises (test-runner:raised-with 'layout-tabs:toggle-side! "not a direction") (layout-tabs:toggle-side! 'west))
  (check-raises (test-runner:raised-with 'layout-tabs:toggle-side! "not a real number") (layout-tabs:toggle-side! left 'deep)))

(define bottom-placement
  (layout-tabs:display-in-side-tabs down 40 '(lines 15) '((unsplittable . #t) (dedicated . #t))
    `((strip . ,(layout-tabs:strip up)) (labels . ,(layout-tabs:labels title)) (collapsible . #t))))

(define (bottom) (layout-tabs:side-tabs down))

(define (bottom-collapsed?) (and (document:node-attribute (bottom) 'collapsed #f) #t))

(test "toggle-all collapses every expanded sidebar, then expands only those it collapsed, and says when it has none to restore"
  (panels!)
  (layout:display-buffer (named "*bottom*") bottom-placement)
  (layout-tabs:set-collapsed! (bottom) #t)
  (test-user:press! "C-c t a")
  (check-equal? '(#t #t) (list (collapsed?) (bottom-collapsed?)))
  (test-user:press! "C-c t a")
  (check-equal? '(#f #t) (list (collapsed?) (bottom-collapsed?)))
  (layout-tabs:set-collapsed! (sidebar) #t)
  (check-equal? '((layout-tabs:toggle-all "no collapsed tabs to restore")) (refusals-on "C-c t a"))
  (layout-tabs:set-collapsed! (sidebar) #f)
  (layout-tabs:set-collapsed! (bottom) #f)
  (test-user:press! "C-c t a")
  (layout-tabs:set-collapsed! (sidebar) #f)
  (test-user:press! "C-c t a")
  (test-user:press! "C-c t a")
  (check-equal? '(#f #t) (list (collapsed?) (bottom-collapsed?))))

(test "focus-side! selects the sidebar's view, expanding it, and from inside it returns to the view the user was in"
  (panels!)
  (layout:select! (view-of counter))
  (layout:select! scratch)
  (layout-tabs:set-collapsed! (sidebar) #t)
  (test-user:press! "C-c t f")
  (check-equal? '(" *Counter*" #f) (list (selected) (collapsed?)))
  (test-user:press! "C-c t f")
  (check-equal? '("*scratch*" #f) (list (selected) (collapsed?))))

(test "a sidebar outlasts C-x 1 in the user's region, C-x o never enters it, and window history leaves it as it is"
  (panels!)
  (test-user:press! "C-x 3 C-x 1")
  (check-equal? '(" *Tabs panel*" "*scratch*") (shown))
  (test-user:press! "C-x 1 C-x o")
  (check-equal? '("*scratch*" #f) (list (selected) (eq? scratch (layout:selected-view))))
  (test-user:press! "C-x o")
  (check (eq? scratch (layout:selected-view)))
  (layout-tabs:set-collapsed! (sidebar) #t)
  (test-user:press! "C-c <left>")
  (check-equal? '(#t (layout:region (layout-split:container (layout:region (layout-tabs:container " *Tabs panel*" " *Counter*")) (layout:region "*scratch*"))))
                (list (collapsed?) (outline))))

(test "a tab the user closes stays closed: C-x t 0, a middle click on it, the part mode's x and C-x 0 in its view"
  (for-each
    (lambda (close!)
      (panels!)
      (layout:select! (view-of counter))
      (close!)
      (test-user:settle)
      (check-equal? '(" *Tabs panel*") (tab-names)))
    (list (lambda () (test-user:press! "C-x t 0"))
          (lambda ()
            (test-user:settle)
            (test-user:click-element! (layout-tabs-test/parts:tab-part "layout-tabs-label" (document:node-start (cadr (children-of (sidebar)))))
                                      "<mouse-2>"))
          (lambda () (test-user:press! "C-x w w x RET"))
          (lambda () (test-user:press! "C-x 0")))))

(test "in a fixed sidebar's view q closes its tab and the last takes the sidebar; C-x b shows the buffer among the user's views; C-x 2 refuses; C-x } widens the sidebar"
  (panels!)
  (layout:select! (view-of counter))
  (test-user:press! "q")
  (check-equal? '(" *Tabs panel*") (tab-names))
  (layout:select! (view-of tabs-panel))
  (test-user:press! "q")
  (check-equal? '(layout:region (layout:region "*scratch*")) (outline))
  (panels!)
  (layout:select! (view-of counter))
  (layout:switch-to-buffer (named "notes"))
  (check-equal? '(" *Tabs panel*" " *Counter*") (tab-names))
  (check-equal? "notes" (selected))
  (check (eq? (layout:region-of scratch) (layout:region-of (layout:selected-view))))
  (layout:select! (view-of counter))
  (check-equal? '((layout-split:split-below "cannot split here")) (refusals-on "C-x 2"))
  (test-user:press! "C-x }")
  (check-equal? '(columns 31) (region-attribute 'size)))

(test "C-x 1 in a sidebar's view says no other views in this region"
  (panels!)
  (layout:select! (view-of counter))
  (check-equal? '((layout:zoom "no other views in this region")) (refusals-on "C-x 1"))
  (check-equal? #f (layout:zoomed-view)))

(test "a sidebar at depth 50 spans one at the bottom at depth 40, and the echo area at depth 90 spans both"
  (panels!)
  (layout:display-buffer (named "*bottom*") bottom-placement)
  (layout:display-buffer (buffers:find " *Echo Area*") (layout-split:display-at-side down 90 'content '((locked . #t))))
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout-split:container (layout:region (layout-tabs:container " *Tabs panel*" " *Counter*"))
                                            (layout-split:container (layout:region "*scratch*") (layout:region (layout-tabs:container "*bottom*"))))
                    (layout:region " *Echo Area*")))
                (outline)))

(test "turning a panel's plugin off leaves its tab and buffer, and turning it on again finds the buffer rather than making another"
  (panels!)
  (unload-owner! (module-owner '(layout-tabs-test panels)))
  (test-user:settle)
  (check-equal? '(" *Tabs panel*" " *Counter*") (tab-names))
  (load-module! '(layout-tabs-test panels))
  (check (eq? counter (buffers:find " *Counter*")))
  (check-equal? '(" *Tabs panel*" " *Counter*") (tab-names)))

(test "the tabs panel lists the sidebar's tabs, and RET on a row selects that tab"
  (panels!)
  (layout:select! (view-of tabs-panel))
  (test-user:settle)
  (check-equal? '("Tabs" "Counter")
                (map test-user:element-text (test-user:elements (test-user:screen) "ui-list-row")))
  (test-user:press! "C-n RET")
  (check-equal? " *Counter*" (selected)))

(test "set-collapsed!, side-tabs and display-in-side-tabs check their arguments"
  (panels!)
  (check-raises (test-runner:raised-with 'layout-tabs:set-collapsed! "not a tabs container") (layout-tabs:set-collapsed! (layout:view-node scratch) #t))
  (check-raises (test-runner:raised-with 'layout-tabs:set-collapsed! "not a boolean") (layout-tabs:set-collapsed! (sidebar) 'yes))
  (layout:set-part-attribute! (sidebar) 'collapsible #f)
  (check-raises (test-runner:raised-with 'layout-tabs:set-collapsed! "not a collapsible tabs container") (layout-tabs:set-collapsed! (sidebar) #t))
  (check-raises (test-runner:raised-with 'layout-tabs:side-tabs "not a direction") (layout-tabs:side-tabs 'west))
  (check-raises (test-runner:raised-with 'layout-tabs:side-tabs "not a real number") (layout-tabs:side-tabs left 'deep))
  (check-equal? '(#t #f) (list (and (layout-tabs:side-tabs left 50) #t) (layout-tabs:side-tabs left 40)))
  (check-raises (test-runner:raised-with 'layout-split:display-at-side "not an association list of unsplittable, dedicated, other-view and locked")
                (layout-tabs:display-in-side-tabs left 50 '(columns 30) '((depth . 3))))
  (check-raises (test-runner:raised-with 'layout-tabs:display-in-side-tabs "not a fraction, (columns n) or (lines n)")
                (layout-tabs:display-in-side-tabs left 50 'content))
  (for-each
    (lambda (attributes message)
      (check-raises (test-runner:raised-with 'layout-tabs:display-in-side-tabs message)
                    (layout-tabs:display-in-side-tabs left 50 '(columns 30) '() attributes)))
    '(((size . 3)) (strip) ((icon . files)) ((strip . sideways)) ((labels . words)) ((collapsed . yes)) ((panel-size columns 30)))
    '("an attribute of the sidebar's region" "not an association list of attributes" "an attribute of a tab, which its view gives"
      "not a strip" "not labels" "not a boolean" "not an attribute of a sidebar's tabs"))
  (check-raises (test-runner:raised-with 'layout-split:display-at-side "not a direction") (layout-tabs:display-in-side-tabs 'west 50 '(columns 30)))
  (check (layout-split:counted-size? '(lines 15)))
  (check (not (layout-split:counted-size? 'content)))
  (check-equal? '(" *Tabs panel*" " *Counter*") (tab-names))
  (check-raises (test-runner:raised-with 'layout-tabs:tabs "not a tabs container") (layout-tabs:tabs (layout:view-node scratch)))
  (check-raises (test-runner:raised-with 'layout-tabs:display-in-side-tabs "not a buffer") (placement "notes")))

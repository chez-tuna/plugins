(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (layout-tabs) (views) (buffers) (document) (commands) (keys)
        (web) (editing) (echo-area) (minibuffer) (completion) (buffer-picker) (layout-test parts))

(define named layout-test/parts:named)
(define atom layout-test/parts:atom)
(define names layout-test/parts:names)
(define selected-name layout-test/parts:selected-name)
(define name-of layout-test/parts:name-of)

(define echo-buffer (buffers:find " *Echo Area*"))
(define files-buffer (named "Files"))
(define term-buffer (named "Term"))

(define sidebar-place
  (layout-tabs:display-in-side-tabs (layout:direction left) 50 '(columns 30) '((unsplittable . #t) (dedicated . #t))
    `((strip . ,(layout-tabs:strip left)) (collapsible . #t))))

(define term-place (layout:display-in-region '() sidebar-place))

(define notes #f)
(define init #f)
(define files #f)
(define term #f)

(define (set-root! part)
  (let ([n (document:length (buffers:document layout:buffer))])
    (buffers:replace! layout:buffer 1 (- n 1) (document:from-datum part))))

(define (yours . parts) (apply layout:region '((other-view . #t)) parts))

(define (row . parts) (apply layout-split:container '((direction . row)) parts))

(define (place-echo!)
  (layout:display-buffer echo-buffer (layout-split:display-at-side (layout:direction down) 90 'content '((locked . #t)))))

(define (end-prompts!)
  (let ([p (minibuffer:current-prompt)])
    (when p
      (parameterize ([web:current-client (test-user:client)])
        (views:call-with-view (layout:selected-view) (lambda () (commands:run minibuffer:abort))))
      (test-user:settle)
      (end-prompts!))))

;; The start: a sidebar of Files and a Term region at the left,
;; the user's region of notes.org and init.ss, notes.org used last, and
;; the echo area below.
(define (start!)
  (end-prompts!)
  (set! notes (views:make (named "notes.org")))
  (set! init (views:make (named "init.ss")))
  (set-root! (yours (row (atom notes) (atom init))))
  (layout:select! init)
  (layout:select! notes)
  (set! files (layout:display-buffer files-buffer sidebar-place))
  (set! term (layout:display-buffer term-buffer term-place))
  (place-echo!)
  (test-user:settle))

(define (sidebar) (layout:region-of files))

(define (size-of node) (document:node-attribute node 'size #f))

(define (reports keys) (test-runner:shown-reports-during (lambda () (test-user:press! keys))))

(define (outline) (layout-test/parts:outline))

(define (datum-of node)
  (car (document:datums (document:slice (buffers:document layout:buffer) (document:node-start node) (document:node-end node)))))

(define (outline-of-region v) (layout-test/parts:outline-of (datum-of (layout:region-of v))))

(define (scratch) (named "*scratch*"))

(define (switch-to-scratch!)
  (scratch)
  (test-user:press! "C-x b")
  (test-user:type! "*scratch*")
  (test-user:press! "RET"))

(commands:define-command (visit)
  "Reads a buffer's name in the minibuffer and shows that buffer in the selected view."
  (layout:switch-to-buffer (named (minibuffer:read "Visit: "))))

(commands:define-command (ask)
  "Asks a question in the minibuffer and discards the answer."
  (guard (c [(cancelled? c) #f]) (minibuffer:read "Q: ")))

(commands:define-command (show-info)
  "Shows *Info* where layout's rules and display action put it."
  (layout:display-buffer (named "*Info*")))

(keys:bind! keys:global "C-c f" visit)
(keys:bind! keys:global "C-c i" show-info)
(keys:bind! keys:global "C-c q" ask)

(test "the start: the screen's region holds a column of the row and the echo area; the row holds the sidebar's region and the user's"
  (start!)
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout-split:container
                      (layout:region (layout-tabs:container "Files" (layout:region "Term")))
                      (layout:region (layout-split:container "notes.org" "init.ss")))
                    (layout:region " *Echo Area*")))
                (outline))
  (check-equal? '((depth . 50) (size columns 30) (unsplittable . #t) (dedicated . #t)) (cadr (datum-of (sidebar))))
  (check (layout:keeps-history? (layout:region-of notes)))
  (check (layout:keeps-history? (layout:region-of term)))
  (check (not (layout:keeps-history? (sidebar))))
  (check (not (layout:keeps-history? (layout:region-of (layout:find-view echo-buffer))))))

(test "C-x 3 in notes.org splits the user's region, and C-c <left> undoes it"
  (start!)
  (test-user:press! "C-x 3")
  (check-equal? '("Files" "notes.org" "notes.org" "init.ss" " *Echo Area*") (names))
  (test-user:press! "C-c <left>")
  (check-equal? '("Files" "notes.org" "init.ss" " *Echo Area*") (names)))

(test "C-x o from notes.org goes to init.ss and back, never into the sidebar"
  (start!)
  (test-user:press! "C-x o")
  (check-equal? "init.ss" (selected-name))
  (test-user:press! "C-x o")
  (check-equal? "notes.org" (selected-name)))

(test "C-x 3 in Files says cannot split here"
  (start!)
  (layout:select! files)
  (check-equal? '((layout-split:split-right "cannot split here")) (reports "C-x 3"))
  (check-equal? '("Files" "notes.org" "init.ss" " *Echo Area*") (names)))

(test "C-x b in Files shows the buffer in notes.org's view and selects it, and the user's region records a step"
  (start!)
  (layout:select! files)
  (switch-to-scratch!)
  (check-equal? "*scratch*" (name-of notes))
  (check (eq? notes (layout:selected-view)))
  (check-equal? "Files" (name-of files))
  (test-user:press! "C-c <left>")
  (check-equal? "notes.org" (name-of notes)))

(test "C-x b in Files after using Term lands in the user's region, not in Term"
  (start!)
  (layout:select! term)
  (layout:select! files)
  (switch-to-scratch!)
  (check-equal? "*scratch*" (name-of notes))
  (check-equal? "Term" (name-of term)))

(test "C-c <left> in Files after a C-x b there steps back the user's region"
  (start!)
  (layout:select! files)
  (switch-to-scratch!)
  (layout:select! files)
  (test-user:press! "C-c <left>")
  (check-equal? "notes.org" (name-of notes))
  (check-equal? "Files" (name-of files)))

(test "C-x <left> in Files says cannot switch buffers here"
  (start!)
  (layout:select! files)
  (check-equal? '((layout:previous-buffer "cannot switch buffers here")) (reports "C-x <left>")))

(test "C-x 1 in Files says no other views in this region"
  (start!)
  (layout:select! files)
  (check-equal? '((layout:zoom "no other views in this region")) (reports "C-x 1"))
  (check-equal? #f (layout:zoomed-view)))

(test "C-x o in Files goes to notes.org"
  (start!)
  (layout:select! files)
  (test-user:press! "C-x o")
  (check (eq? notes (layout:selected-view))))

(test "C-x 0 in Files deletes its tab, selects notes.org, and records nothing"
  (start!)
  (layout:select! files)
  (test-user:press! "C-x 0")
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout-split:container
                      (layout:region (layout-tabs:container (layout:region "Term")))
                      (layout:region (layout-split:container "notes.org" "init.ss")))
                    (layout:region " *Echo Area*")))
                (outline))
  (check (eq? notes (layout:selected-view)))
  (check-equal? '((layout:history-back "no more back history in this region")) (reports "C-c <left>")))

(test "C-x t 0 on Term, the last tab, takes the sidebar's region with it, and the user's region fills the row's place"
  (start!)
  (layout:select! files)
  (test-user:press! "C-x 0")
  (layout:select! term)
  (test-user:press! "C-x t 0")
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout:region (layout-split:container "notes.org" "init.ss"))
                    (layout:region " *Echo Area*")))
                (outline))
  (check (eq? notes (layout:selected-view))))

(test "C-x 3 in Term splits Term's region, and C-c <left> undoes it"
  (start!)
  (layout:select! term)
  (test-user:press! "C-x 3")
  (check-equal? '(layout:region (layout-split:container "Term" "Term")) (outline-of-region term))
  (test-user:press! "C-c <left>")
  (check-equal? '(layout:region "Term") (outline-of-region term)))

(test "C-x 0 in Term alone says the last view of its region"
  (start!)
  (layout:select! term)
  (check-equal? '((layout:delete-view "the last view of its region")) (reports "C-x 0")))

(test "C-x t 2 in Term says cannot split here, since its tabs are in the sidebar's region"
  (start!)
  (layout:select! term)
  (check-equal? '((layout-tabs:new-tab "cannot split here")) (reports "C-x t 2")))

(test "C-x o in Term alone goes to notes.org"
  (start!)
  (layout:select! term)
  (test-user:press! "C-x o")
  (check (eq? notes (layout:selected-view))))

(test "C-x } three times in Files widens the sidebar to 33 columns"
  (start!)
  (layout:select! files)
  (test-user:press! "C-x }")
  (test-user:press! "C-x }")
  (test-user:press! "C-x }")
  (check-equal? '(columns 33) (size-of (sidebar))))

(test "C-x w d dedicates the user's region; then C-x b there says no view can show the buffer"
  (start!)
  (test-user:press! "C-x w d")
  (check-equal? #t (document:node-attribute (layout:region-of notes) 'dedicated #f))
  (scratch)
  (check-equal? '((layout:display-buffer "no view can show the buffer"))
                (test-runner:shown-reports-during switch-to-scratch!))
  (check-equal? '("notes.org" "init.ss") (map name-of (list notes init)))
  (check (not (memq (scratch) (map views:buffer (layout:views)))))
  (test-user:press! "C-x w d")
  (check-equal? #f (document:node-attribute (layout:region-of notes) 'dedicated #f)))

(test "the first prompt places the minibuffer's line, and C-c <left> after the command restores notes.org"
  (start!)
  (test-user:press! "C-c f")
  (check (exists (lambda (v) (eq? v (minibuffer:prompt-view (minibuffer:current-prompt)))) (layout:views)))
  (test-user:type! "plan.org")
  (test-user:press! "RET")
  (check-equal? "plan.org" (name-of notes))
  (test-user:press! "C-c <left>")
  (check-equal? "notes.org" (name-of notes)))

(test "C-x o reaches a waiting prompt after the user's views, and never once it ends"
  (start!)
  (test-user:press! "C-c q")
  (let ([prompt (minibuffer:prompt-view (minibuffer:current-prompt))])
    (layout:select! notes)
    (test-user:press! "C-x o")
    (check (eq? init (layout:selected-view)))
    (test-user:press! "C-x o")
    (check (eq? prompt (layout:selected-view)))
    (test-user:press! "C-g")
    (layout:select! init)
    (test-user:press! "C-x o")
    (check (eq? notes (layout:selected-view)))
    (test-user:press! "C-x o")
    (check (eq? init (layout:selected-view)))))

(test "at a fresh start the echo area goes beside the user's region, which it does not wrap"
  (end-prompts!)
  (set! notes (views:make (named "notes.org")))
  (set-root! (yours (atom notes)))
  (layout:select! notes)
  (place-echo!)
  (check-equal? '(layout:region (layout-split:container (layout:region "notes.org") (layout:region " *Echo Area*"))) (outline))
  (check-equal? #t (document:node-attribute (layout:region-of notes) 'other-view #f)))

(test "w l in the part mode wraps notes.org in a region that sets other-view, and a split in it is its step"
  (start!)
  (test-user:press! "C-x w w")
  (test-user:press! "w l")
  (test-user:press! "RET")
  (let ([r (layout:region-of notes)])
    (check-equal? #t (document:node-attribute r 'other-view #f))
    (check (not (eq? (document:node-start r) (document:node-start (layout:region-of init))))))
  (test-user:press! "C-x 3")
  (check-equal? '(layout:region (layout-split:container "notes.org" "notes.org")) (outline-of-region notes))
  (test-user:press! "C-c <left>")
  (check-equal? '(layout:region "notes.org") (outline-of-region notes)))

(test "a plugin's split-view! on Files splits it: the rules bind only the user's commands"
  (start!)
  (layout-split:split-view! files (layout-split:direction column))
  (check-equal? '(layout:region (layout-tabs:container (layout-split:container "Files" "Files") (layout:region "Term")))
                (outline-of-region files)))

(test "C-x o in init.ss, alone in a region wrapped inside the user's, goes to notes.org"
  (start!)
  (layout:select! init)
  (test-user:press! "C-x w w")
  (test-user:press! "w l")
  (test-user:press! "RET")
  (check (not (= (document:node-start (layout:region-of init)) (document:node-start (layout:region-of notes)))))
  (test-user:press! "C-x o")
  (check (eq? notes (layout:selected-view))))

(test "C-x 0 in notes.org in a dedicated user's region selects init.ss, not Files"
  (start!)
  (layout:select! init)
  (layout:select! files)
  (layout:select! notes)
  (test-user:press! "C-x w d")
  (test-user:press! "C-x 0")
  (check (eq? init (layout:selected-view))))

(test "C-x } in notes.org, alone beside the sidebar, takes a column from the sidebar"
  (start!)
  (layout:delete-part! (layout:view-node init))
  (layout:select! notes)
  (test-user:press! "C-x }")
  (check-equal? '(columns 29) (size-of (sidebar))))

(test "q in a dedicated region deletes the part rather than show another buffer there; C-x <right> and bury-buffer say cannot switch buffers here"
  (start!)
  (layout:select! files)
  (check-equal? '((layout:next-buffer "cannot switch buffers here")) (reports "C-x <right>"))
  (check-equal? '((layout:bury-buffer "cannot switch buffers here"))
                (test-runner:shown-reports-during (lambda () (commands:run layout:bury-buffer))))
  (commands:run layout:quit-view)
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout-split:container
                      (layout:region (layout-tabs:container (layout:region "Term")))
                      (layout:region (layout-split:container "notes.org" "init.ss")))
                    (layout:region " *Echo Area*")))
                (outline))
  (check (eq? notes (layout:selected-view))))

(test "C-x w d refuses a locked region and the screen's; a display action makes no view in a region that refuses splits or keeps its buffers"
  (start!)
  (layout:select! (layout:find-view echo-buffer))
  (check-equal? '((layout:toggle-dedicated "a locked part")) (reports "C-x w d"))
  (layout:select! files)
  (check-equal? #f (layout-tabs:display-in-new-tab (scratch)))
  (check-equal? #f (layout-split:display-below (scratch)))
  (check-equal? #f (layout:display-in-selected-view (scratch)))
  (check-equal? "Files" (name-of files))
  (let ([lone (views:make (named "lone"))])
    (set-root! (atom lone))
    (layout:select! lone)
    (check-equal? '((layout:toggle-dedicated "the screen's region")) (reports "C-x w d"))))

(test "display-in-region wraps only a view its action made, and checks its rules"
  (start!)
  (let ([again (layout:display-buffer term-buffer term-place)])
    (check (eq? term again))
    (check-equal? '(layout:region "Term") (outline-of-region term)))
  (check-raises (test-runner:raised-with 'layout:display-in-region "not an association list of unsplittable, dedicated, other-view and locked")
                (layout:display-in-region '((depth . 50)) sidebar-place))
  (check-raises (test-runner:raised-with 'layout:display-in-region "not a procedure") (layout:display-in-region '() 'place)))

(define (wide view client) (values 200 60))

(test "C-x b in Files shows the buffer in the view use-other-view chooses and splits nothing, beside one view of the user's or views over the split thresholds"
  (start!)
  (layout:delete-part! (layout:view-node init))
  (layout:select! files)
  (switch-to-scratch!)
  (check-equal? '("Files" "*scratch*" " *Echo Area*" " *Minibuf*") (names))
  (check (eq? notes (layout:selected-view)))
  (advice-add! views:body-size wide)
  (start!)
  (layout:select! files)
  (switch-to-scratch!)
  (advice-remove! views:body-size wide)
  (check-equal? '("Files" "*scratch*" "init.ss" " *Echo Area*" " *Minibuf*") (names))
  (check (eq? notes (layout:selected-view))))

(test "other-view-for gives the view use-other-view would show a buffer in, and shows nothing"
  (start!)
  (layout:select! files)
  (check (eq? notes (layout:other-view-for (scratch))))
  (check-equal? "notes.org" (name-of notes))
  (layout:select! init)
  (check (eq? notes (layout:other-view-for (scratch))))
  (layout:delete-part! (layout:view-node notes))
  (check-equal? #f (layout:other-view-for (scratch)))
  (check-raises (test-runner:raised-with 'layout:other-view-for "not a buffer") (layout:other-view-for "notes")))

(test "a display made by a key typed at a prompt is part of the step of the command that read, which is one step"
  (start!)
  (test-user:press! "C-c f")
  (test-user:press! "C-c i")
  (test-user:type! "plan.org")
  (test-user:press! "RET")
  (check-equal? "plan.org" (name-of notes))
  (test-user:press! "C-c <left>")
  (check-equal? '("Files" "notes.org" "init.ss" " *Echo Area*" " *Minibuf*") (names))
  (check-equal? '((layout:history-back "no more back history in this region")) (reports "C-c <left>")))

(test "region-of takes a part too, and allows-splitting? and dedicated? read a region's rules"
  (start!)
  (let ([u (layout:region-of notes)])
    (check (eq? u (layout:region-of (layout:view-node notes))))
    (check-equal? 0 (document:node-start (layout:region-of u)))
    (check (layout:allows-splitting? u))
    (check (not (layout:dedicated? u)))
    (check (not (layout:allows-splitting? (sidebar))))
    (check (layout:dedicated? (sidebar)))
    (check (not (layout:allows-splitting? (layout:region-of (layout:find-view echo-buffer)))))
    (check-raises (test-runner:raised-with 'layout:allows-splitting? "not a region of the layout") (layout:allows-splitting? (layout:view-node notes)))
    (check-raises (test-runner:raised-with 'layout:region-of "not a view or a part") (layout:region-of 'notes))))

(test "unloading echo-area removes its region, the column collapses, and the user's region keeps its history"
  (start!)
  (test-user:press! "C-x 3")
  (unload-owner! (module-owner '(echo-area)))
  (check-equal? '(layout:region
                  (layout-split:container
                    (layout:region (layout-tabs:container "Files" (layout:region "Term")))
                    (layout:region (layout-split:container "notes.org" "notes.org" "init.ss"))))
                (outline))
  (test-user:press! "C-c <left>")
  (check-equal? '("Files" "notes.org" "init.ss") (names)))

#!tuna
(import (buffers) (document) (views) (files) (jobs) (hooks) (options) (tables) (commands) (keys) (modes) (ask) (faces) (haml)
        (web) (only (files disk) plain-text-format) (diff-gutter hunks))

(define %self (current-owner))

(tables:define-table keymap
  "Keys of diff-gutter:mode, diff-hl's: moving to, showing, reverting, staging and unstaging a file buffer's changes.")

(tables:define-table repeat-keymap
  "Keys that go on moving, reverting, staging and unstaging after a command of diff-gutter:keymap, as diff-hl's do under repeat-mode.")

(tables:define-table mark-keymap
  "Keys at a change mark in the gutter.")

(tables:define-table stage-button-keymap "Keys at an opened change's Stage button.")
(tables:define-table unstage-button-keymap "Keys at an opened change's Unstage button.")
(tables:define-table revert-button-keymap "Keys at an opened change's Revert button.")
(tables:define-table close-button-keymap "Keys at an opened change's Close button.")

(modes:define-minor-mode mode
  "Whether a file buffer's lines that differ from its base are marked in the gutter, and its changes moved to, shown, reverted and staged."
  (default #t)
  (keymap keymap)
  (on-change (lambda (on?) (%follow-buffers!))))

(define-enumeration staged-look (hollow filled) %staged-looks)

(define-enumeration change-kind (added changed deleted) %change-kinds)

(options:define-option staged-style (staged-look hollow) (lambda (v) (and (memq v (enum-set->list (enum-set-universe (%staged-looks)))) #t))
  "How a staged change's mark is drawn: hollow, an outline, as Zed draws it; or filled, as an unstaged one.")

(hooks:define-hook base-finders
  "Procedures of a buffer that return its diff-gutter:base, or #f; called in a task, by depth, the first base returned being the buffer's.")

(define-record-type (%base %make-base base?)
  (sealed #t)
  (fields committed staged stage!))

(define (base committed staged stage!)
  (unless (or (not committed) (bytevector? committed))
    (assertion-violation 'diff-gutter:base "neither a bytevector nor #f" committed))
  (unless (or (not staged) (bytevector? staged))
    (assertion-violation 'diff-gutter:base "neither a bytevector nor #f" staged))
  (unless (or (not stage!) (procedure? stage!))
    (assertion-violation 'diff-gutter:base "neither a procedure nor #f" stage!))
  (%make-base committed staged stage!))

(define (base-committed b) (unless (base? b) (assertion-violation 'diff-gutter:base-committed "not a base" b)) (%base-committed b))
(define (base-staged b) (unless (base? b) (assertion-violation 'diff-gutter:base-staged "not a base" b)) (%base-staged b))
(define (base-stage! b) (unless (base? b) (assertion-violation 'diff-gutter:base-stage! "not a base" b)) (%base-stage! b))

;; A hunk's lines are anchored, so its mark moves with the text while
;; the next diff is pending; the rest is as the diff found it.
(define-record-type (%hunk %make-hunk hunk?)
  (sealed #t)
  (fields start end found))

(define (%check-hunk who h) (unless (hunk? h) (assertion-violation who "not a hunk" h)))
(define (hunk-start h) (%check-hunk 'diff-gutter:hunk-start h) (buffers:anchor-position (%hunk-start h)))
(define (hunk-end h) (%check-hunk 'diff-gutter:hunk-end h) (buffers:anchor-position (%hunk-end h)))
(define (hunk-kind h) (%check-hunk 'diff-gutter:hunk-kind h) (found-kind (%hunk-found h)))
(define (hunk-staged? h) (%check-hunk 'diff-gutter:hunk-staged? h) (and (found-staged? (%hunk-found h)) #t))
(define (hunk-old-text h) (%check-hunk 'diff-gutter:hunk-old-text h) (document:text (found-old (%hunk-found h))))

(define-record-type %state
  (sealed #t)
  (fields (mutable base) (mutable hunks) (mutable s-hunks) (mutable version) (mutable job) (mutable again?)
          (mutable finding) (mutable find-again?) (mutable waiters) (mutable opened))
  (protocol (lambda (new) (lambda () (new #f '() '() #f #f #f #f #f '() '())))))

(define %states (make-weak-eq-hashtable))

(define (%state-of b) (eq-hashtable-ref %states b #f))

(define (%on? b) (and (buffers:live? b) (buffers:with-buffer b (mode))))

(jobs:define-worker (%finder input emit)
  (import (diff-gutter hunks))
  (emit (find-hunks (vector-ref input 0) (vector-ref input 1) (vector-ref input 2) (vector-ref input 3))))

(jobs:define-worker (%stager input emit)
  (import (diff-gutter hunks))
  (emit (replaced-lines (vector-ref input 0) (vector-ref input 1) (vector-ref input 2) (vector-ref input 3))))

(define (%busy? st) (or (%state-job st) (%state-finding st)))

(define (%current? b st)
  (and (not (%busy? st)) (or (not (%state-base st)) (eqv? (%state-version st) (buffers:version b)))))

(define (%wake! b st)
  (when (%current? b st)
    (let ([waiters (%state-waiters st)])
      (%state-waiters-set! st '())
      (for-each (lambda (resume) (resume void)) waiters))))

(define (%opened-key h) (list (hunk-start h) (hunk-kind h) (hunk-staged? h) (hunk-old-text h)))

(define (%install! b st found version)
  (let* ([opened (map %opened-key (%state-opened st))]
         [hunks (map (lambda (f)
                       (%make-hunk (buffers:anchor b (found-start f)) (buffers:anchor-after b (found-end f)) f))
                     (vector-ref found 0))])
    (%state-hunks-set! st hunks)
    (%state-s-hunks-set! st (vector-ref found 1))
    (%state-version-set! st version)
    (%state-opened-set! st (filter (lambda (h) (member (%opened-key h) opened)) hunks))
    (%draw-opened! b st)))

(define (%clear! b st)
  (%state-hunks-set! st '())
  (%state-s-hunks-set! st '())
  (%state-version-set! st #f)
  (%state-opened-set! st '())
  (%draw-opened! b st))

;; A base is decoded as the buffer was, so a buffer read literally
;; compares and stages byte for byte.
(define (%text-format-of b) (if (files:path b) (files:text-format b) plain-text-format))

;; One diff runs per buffer; an edit while it runs owes one more, so the
;; marks follow the latest text and a burst of keys runs at most two. A
;; diff that fails, as for a base whose bytes are not text, drops the
;; base, so no waiter waits for a diff that cannot end and no edit starts
;; another; the job reports the failure.
(define (%diff! b)
  (let ([st (%state-of b)])
    (when (and st (%state-base st))
      (if (%state-job st)
          (%state-again?-set! st #t)
          (let ([base (%state-base st)] [version (buffers:version b)])
            (%state-again?-set! st #f)
            (%state-job-set! st
              (call-as-owner %self
                (lambda ()
                  (jobs:start %finder (vector (buffers:document b) (%base-committed base) (%base-staged base) (%text-format-of b))
                    (lambda (found)
                      (%state-job-set! st #f)
                      (when (and (buffers:live? b) (eq? st (%state-of b)))
                        (if (and (eq? base (%state-base st)) (fx= version (buffers:version b)) (not (%state-again? st)))
                            (%install! b st found version)
                            (%diff! b)))
                      (%wake! b st))
                    (lambda (ended)
                      (when ended
                        (%state-job-set! st #f)
                        (%state-base-set! st #f)
                        (when (buffers:live? b) (%clear! b st))
                        (%wake! b st))))))))))))

(define (%find-base b)
  (exists (lambda (finder) (guard (c [(not (cancelled? c)) (report c) #f]) (finder b)))
          (hooks:entries base-finders)))

;; A base found while another find is under way is set aside for the
;; latest one, so a git command ended twice reads the index twice at most.
(define (%find! b)
  (when (%on? b)
    (let ([st (or (%state-of b) (let ([st (make-%state)]) (eq-hashtable-set! %states b st) st))])
      (if (%state-finding st)
          (%state-find-again?-set! st #t)
          (%state-finding-set! st
            (call-as-owner %self
              (lambda ()
                (spawn-task
                  (lambda (restore)
                    (let loop ()
                      (%state-find-again?-set! st #f)
                      (let ([found (%find-base b)])
                        (cond
                          [(%state-find-again? st) (loop)]
                          [(buffers:live? b)
                           (unless (or (not found) (base? found))
                             (report (condition (make-who-condition 'diff-gutter:base-finders)
                                                (make-message-condition "a finder returned what is not a base")
                                                (make-irritants-condition (list found)))))
                           (%state-finding-set! st #f)
                           (%state-base-set! st (and (base? found) found))
                           (if (%state-base st) (%diff! b) (%clear! b st))
                           (%wake! b st)]
                          [else (%state-finding-set! st #f)]))))))))))))

(define (refresh-base! buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'diff-gutter:refresh-base! "not a buffer" buffer))
  (%find! buffer))

(define (%follow! b)
  (if (%on? b)
      (%find! b)
      (let ([st (%state-of b)])
        (when st
          (%clear! b st)
          (eq-hashtable-delete! %states b)))))

(define (%follow-buffers!)
  (for-each (lambda (b) (when (or (files:path b) (%state-of b)) (%follow! b))) (buffers:all)))

(define %edited (make-weak-eq-hashtable))

(define (%edited! b edit)
  (let ([st (%state-of b)])
    (when (and st (%state-base st))
      (eq-hashtable-set! %edited b #t))))

(define (%diff-edited ended)
  (let ([bs (vector->list (hashtable-keys %edited))])
    (hashtable-clear! %edited)
    (for-each (lambda (b) (when (buffers:live? b) (%diff! b))) bs))
  (ended))

(define (hunks buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'diff-gutter:hunks "not a buffer" buffer))
  (let ([st (%state-of buffer)]) (if st (%state-hunks st) '())))

(define (%wait-current! b st)
  (unless (%current? b st)
    (when (and (not (%busy? st)) (%state-base st))
      (%diff! b))
    (suspend (lambda (resume) (%state-waiters-set! st (cons resume (%state-waiters st)))))
    (%wait-current! b st)))

(define (current-hunks buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'diff-gutter:current-hunks "not a buffer" buffer))
  (unless (current-task)
    (assertion-violation 'diff-gutter:current-hunks "not in a task"))
  (let ([st (%state-of buffer)])
    (if st
        (begin (%wait-current! buffer st) (%state-hunks st))
        '())))

(define (%draw-mark node view)
  (let ([staged? (document:node-attribute node 'staged #f)])
    (haml (:span.diff-gutter-mark ([data-kind (document:node-attribute node 'kind "changed")]
                                   [data-staged staged?]
                                   [data-hollow (and staged? (eq? (document:node-attribute node 'look 'hollow) 'hollow))]
                                   [data-keymap (views:keymap-mark mark-keymap)])))))

(buffers:define-kind %mark (content atom) (draw %draw-mark))

(define (%mark-datum h look)
  (%mark (list (cons 'kind (symbol->string (hunk-kind h))) (cons 'staged (hunk-staged? h)) (cons 'look look))))

(define (%marks view client start end)
  (let* ([b (views:buffer view)] [st (and b (%state-of b))])
    (and st (%state-base st) (%on? b)
         (let* ([doc (buffers:document b)] [first (document:line doc start)] [last (document:line doc end)]
                [look (buffers:with-buffer b (staged-style))])
           (fold-right
             (lambda (h acc)
               (let* ([s (hunk-start h)] [e (hunk-end h)]
                      [from (document:line doc s)]
                      [to (if (fx< s e) (document:line doc (fx- e 1)) from)]
                      [datum (%mark-datum h look)])
                 (let loop ([line (fxmin to last)] [acc acc])
                   (if (fx< line (fxmax from first))
                       acc
                       (loop (fx- line 1) (cons (list (document:line-start doc line) datum) acc))))))
             '() (%state-hunks st))))))

(define (%button keymap label)
  (haml (:button.ui-button ([type "button"] [tabindex "-1"] [data-keymap (views:keymap-mark keymap)]) label)))

(define (%draw-old node view)
  (let ([old (document:node-attribute node 'old "")])
    (haml (:div.diff-gutter-old
            (unless (string=? old "")
              (:div.diff-gutter-old-lines ([data-face (symbol->string faces:diff.minus)]) old))
            (:div.diff-gutter-buttons
              (unless (document:node-attribute node 'staged #f) (%button stage-button-keymap "Stage"))
              (when (document:node-attribute node 'unstage #f) (%button unstage-button-keymap "Unstage"))
              (%button revert-button-keymap "Revert")
              (%button close-button-keymap "Close"))))))

(buffers:define-kind %old (content atom) (draw %draw-old))

(buffers:define-layer %opened-layer)

(define (%draw-opened! b st)
  (when (buffers:live? b)
    (buffers:set-spans! (buffers:layer b %opened-layer) 0 (document:length (buffers:document b))
      (map (lambda (h)
             (let ([f (%hunk-found h)] [s (hunk-start h)])
               (list s s (list (cons 'before (%old (list (cons 'old (hunk-old-text h)) (cons 'staged (hunk-staged? h))
                                                       (cons 'unstage (and (found-unstaging f) #t)))))))))
           (%state-opened st)))))

;; A mark and an opened hunk's buttons are clicked away from point, so a
;; click acts where it lands.
(define (%place)
  (let* ([e (keys:command-event)] [posn (and (keys:event? e) (keys:event-start e))])
    (if posn
        (values (views:posn-view posn) (views:posn-point posn))
        (let ([v (views:current)]) (values v (and v (views:point v)))))))

(define (%view-buffer who view)
  (let ([b (and view (views:buffer view))])
    (unless b (error who "no buffer here"))
    (unless (%on? b) (error who "diff-gutter:mode is off"))
    b))

(define (%hunk-at st b p)
  (let ([line-start (document:line-start (buffers:document b) (document:line (buffers:document b) p))])
    (find (lambda (h)
            (let ([s (hunk-start h)] [e (hunk-end h)])
              (if (fx= s e) (fx= s (fxmax line-start 1)) (and (fx<= s p) (fx< p e)))))
          (%state-hunks st))))

(define (%sorted-hunks st) (list-sort (lambda (a b) (fx< (hunk-start a) (hunk-start b))) (%state-hunks st)))

(define (%next-hunk st p backward?)
  (if backward?
      (let ([before (filter (lambda (h) (fx< (hunk-start h) p)) (%sorted-hunks st))])
        (and (pair? before) (car (last-pair before))))
      (find (lambda (h) (fx> (hunk-start h) p)) (%sorted-hunks st))))

(define (%move-to-hunk! who backward?)
  (let-values ([(view p) (%place)])
    (let* ([b (%view-buffer who view)] [st (%state-of b)] [h (and st (%next-hunk st p backward?))])
      (unless h (error who "No further hunks found"))
      (views:set-point! view (hunk-start h)))))

(commands:define-command (next-hunk)
  "Moves point to the first line of the next change."
  (%move-to-hunk! 'diff-gutter:next-hunk #f))

(commands:define-command (previous-hunk)
  "Moves point to the first line of the previous change."
  (%move-to-hunk! 'diff-gutter:previous-hunk #t))

(define (%toggle! b st h)
  (%state-opened-set! st (if (memq h (%state-opened st)) (remq h (%state-opened st)) (cons h (%state-opened st))))
  (%draw-opened! b st))

(commands:define-command (show-hunk)
  "Opens the change at point in place, its base lines drawn above it with buttons to stage, unstage, revert and close it, or closes it when open."
  (let-values ([(view p) (%place)])
    (let* ([b (%view-buffer 'diff-gutter:show-hunk view)] [st (%state-of b)] [h (and st (%hunk-at st b p))])
      (unless h (error 'diff-gutter:show-hunk "No hunk at point"))
      (%toggle! b st h))))

(define (%show-adjacent! who backward?)
  (let-values ([(view p) (%place)])
    (let* ([b (%view-buffer who view)] [st (%state-of b)] [h (and st (%next-hunk st p backward?))])
      (if h
          (begin
            (%state-opened-set! st (list h))
            (%draw-opened! b st)
            (views:set-point! view (hunk-start h)))
          (ask:message (if backward? "There is no previous change" "There is no next change"))))))

(commands:define-command (show-next-hunk)
  "Closes the opened changes, moves to the next change and opens it."
  (%show-adjacent! 'diff-gutter:show-next-hunk #f))

(commands:define-command (show-previous-hunk)
  "Closes the opened changes, moves to the previous change and opens it."
  (%show-adjacent! 'diff-gutter:show-previous-hunk #t))

(commands:define-command (close-hunk)
  "Closes the opened change at point."
  (let-values ([(view p) (%place)])
    (let* ([b (%view-buffer 'diff-gutter:close-hunk view)] [st (%state-of b)] [h (and st (%hunk-at st b p))])
      (when (and h (memq h (%state-opened st)))
        (%toggle! b st h)))))

(define (%current-hunk who b p)
  (let ([st (%state-of b)])
    (unless st (error who "No hunk at point"))
    (%wait-current! b st)
    (or (%hunk-at st b p) (error who "No hunk at point"))))

(commands:define-command (revert-hunk)
  "Takes the change at point one step back, as one edit, unsaved: an unstaged change's lines become the staged text's, a staged change's the committed text's."
  (let-values ([(view p) (%place)])
    (let* ([b (%view-buffer 'diff-gutter:revert-hunk view)] [h (%current-hunk 'diff-gutter:revert-hunk b p)])
      (buffers:replace! b (hunk-start h) (hunk-end h) (found-old (%hunk-found h)))
      (ask:message "Hunk reverted"))))

;; A region that ends at a line's start holds none of that line.
(define (%region-lines view)
  (let ([m (views:mark view)] [p (views:point view)])
    (and m (not (fx= m p))
         (let* ([doc (buffers:document (views:buffer view))] [lo (fxmin m p)] [hi (fxmax m p)]
                [first (document:line doc lo)] [last (document:line doc hi)])
           (cons (fx- first 1) (if (fx= hi (document:line-start doc last)) (fx- last 1) last))))))

(define (%staging-base who b)
  (let ([st (%state-of b)])
    (unless (and st (%state-base st)) (error who "No hunk at point"))
    (unless (%base-stage! (%state-base st)) (error who "Staging is not supported here"))
    st))

(define (%write-staged! b st source replacements)
  (let* ([base (%state-base st)]
         [bytes (call-as-owner %self (lambda () (jobs:call %stager (vector (%base-staged base) source replacements (%text-format-of b)))))])
    ((%base-stage! base) bytes)
    (%find! b)))

(define (%count-message n one many)
  (if (fx= n 1) one (format many n)))

(define (%touches? h lines)
  (let ([r (found-lines (%hunk-found h))])
    (if (fx= (car r) (cdr r))
        (fx<= (car lines) (car r) (cdr lines))
        (and (fx< (car r) (cdr lines)) (fx< (car lines) (cdr r))))))

(commands:define-command (stage-hunk)
  "Writes the change at point into the staged text as the buffer has it, unsaved text included, or the changed lines the region holds."
  (define who 'diff-gutter:stage-hunk)
  (let-values ([(view p) (%place)])
    (let* ([b (%view-buffer who view)] [region (%region-lines view)])
      (%staging-base who b)
      (%find! b)
      (let ([st (%state-of b)])
        (%wait-current! b st)
        (%staging-base who b)
        (if region
            (let ([replacements (region-replacements (%state-s-hunks st) (car region) (cdr region))])
              (when (null? replacements) (error who "No hunk in the region"))
              (%write-staged! b st (buffers:document b) replacements)
              (ask:message (%count-message (length replacements) "Hunk staged" "Staged ~a hunks")))
            (let ([h (or (%hunk-at st b p) (error who "No hunk at point"))])
              (when (hunk-staged? h) (error who "Hunk already staged"))
              (let ([f (%hunk-found h)])
                (%write-staged! b st (buffers:document b)
                                (list (list (car (found-staged-lines f)) (cdr (found-staged-lines f)) (car (found-lines f)) (cdr (found-lines f)))))
                (ask:message "Hunk staged"))))))))

(commands:define-command (unstage-hunk)
  "Puts the committed lines back into the staged text for the change at point, or for the changes the region touches."
  (define who 'diff-gutter:unstage-hunk)
  (let-values ([(view p) (%place)])
    (let* ([b (%view-buffer who view)] [region (%region-lines view)])
      (%staging-base who b)
      (%find! b)
      (let ([st (%state-of b)])
        (%wait-current! b st)
        (%staging-base who b)
        (let* ([chosen (if region
                           (filter (lambda (h) (%touches? h region)) (%state-hunks st))
                           (let ([h (%hunk-at st b p)]) (if h (list h) (error who "No hunk at point"))))]
               [replacements (fold-left (lambda (acc h) (let ([u (found-unstaging (%hunk-found h))]) (if (and u (not (member u acc))) (cons u acc) acc)))
                                        '() chosen)])
          (when (null? replacements) (error who "Hunk has nothing staged"))
          (%write-staged! b st (%base-committed (%state-base st)) replacements)
          (ask:message (%count-message (length replacements) "Hunk unstaged" "Unstaged ~a hunks")))))))

(keys:bind! keymap "C-x v ]" next-hunk)
(keys:bind! keymap "C-x v [" previous-hunk)
(keys:bind! keymap "C-x v n" revert-hunk)
(keys:bind! keymap "C-x v *" show-hunk)
(keys:bind! keymap "C-x v S" stage-hunk)
(keys:bind! keymap "C-x v U" unstage-hunk)
(keys:bind! keymap "C-x v }" show-next-hunk)
(keys:bind! keymap "C-x v {" show-previous-hunk)
(keys:bind! repeat-keymap "]" next-hunk)
(keys:bind! repeat-keymap "[" previous-hunk)
(keys:bind! repeat-keymap "n" revert-hunk)
(keys:bind! repeat-keymap "S" stage-hunk)
(keys:bind! repeat-keymap "U" unstage-hunk)
(tables:set! keys:repeat-keymaps repeat-keymap)

(for-each
  (lambda (keymap command)
    (keys:bind! keymap "<mouse-1>" command)
    (keys:bind! keymap "<down-mouse-1>" keys:ignore)
    (keys:bind! keymap "<drag-mouse-1>" keys:ignore))
  (list mark-keymap stage-button-keymap unstage-button-keymap revert-button-keymap close-button-keymap)
  (list show-hunk stage-hunk unstage-hunk revert-hunk close-hunk))

(tables:set! commands:region-commands stage-hunk #t)
(tables:set! commands:region-commands unstage-hunk #t)
(tables:set! views:gutter-sources %marks (views:gutter-column 10 "diff-gutter" 0.5))
(tables:set! web:stylesheets 'diff-gutter "diff-gutter/diff-gutter.css")
(hooks:add! files:after-visit %follow!)
(hooks:add! files:after-save %follow!)
(hooks:add! files:after-revert %follow!)
(hooks:add! buffers:after-edit %edited!)
(advice-add! batch-ended %diff-edited)
(%follow-buffers!)

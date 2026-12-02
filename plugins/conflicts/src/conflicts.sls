#!tuna
(import (buffers) (document) (views) (layout) (layout-split) (files) (keys) (commands) (modes) (hooks) (options) (tables)
        (faces) (ask) (web) (haml))

(define %self (current-owner))

;; A conflict's positions are those of the text it was read from; the
;; plugin reads a buffer's conflicts again at every version.
(define-record-type (%side %make-side side?)
  (sealed #t)
  (fields label text start end))

(define-record-type (%conflict %make-conflict conflict?)
  (sealed #t)
  (fields start end sides base nested?))

(define (%check-position who v) (unless (and (fixnum? v) (fx>= v 0)) (assertion-violation who "not a position" v)))

(define (side label text start end)
  (unless (string? label) (assertion-violation 'conflicts:side "not a string" label))
  (unless (string? text) (assertion-violation 'conflicts:side "not a string" text))
  (unless (eq? (not start) (not end)) (assertion-violation 'conflicts:side "start and end are both positions or both #f" (list start end)))
  (when start (%check-position 'conflicts:side start) (%check-position 'conflicts:side end))
  (%make-side label text start end))

(define (side-label s) (unless (side? s) (assertion-violation 'conflicts:side-label "not a side" s)) (%side-label s))
(define (side-text s) (unless (side? s) (assertion-violation 'conflicts:side-text "not a side" s)) (%side-text s))
(define (side-start s) (unless (side? s) (assertion-violation 'conflicts:side-start "not a side" s)) (%side-start s))
(define (side-end s) (unless (side? s) (assertion-violation 'conflicts:side-end "not a side" s)) (%side-end s))

(define (conflict start end sides base)
  (%check-position 'conflicts:conflict start)
  (%check-position 'conflicts:conflict end)
  (unless (and (list? sides) (fx>= (length sides) 2) (for-all side? sides))
    (assertion-violation 'conflicts:conflict "not a list of two sides or more" sides))
  (unless (or (not base) (side? base)) (assertion-violation 'conflicts:conflict "not a side or #f" base))
  (%make-conflict start end sides base #f))

;; A conflict inside another's side is no conflict the keys can resolve;
;; it is kept only so they can say why.
(define (nested-conflict start end)
  (%check-position 'conflicts:nested-conflict start)
  (%check-position 'conflicts:nested-conflict end)
  (%make-conflict start end '() #f #t))

(define (conflict-start c) (unless (conflict? c) (assertion-violation 'conflicts:conflict-start "not a conflict" c)) (%conflict-start c))
(define (conflict-end c) (unless (conflict? c) (assertion-violation 'conflicts:conflict-end "not a conflict" c)) (%conflict-end c))
(define (conflict-sides c) (unless (conflict? c) (assertion-violation 'conflicts:conflict-sides "not a conflict" c)) (%conflict-sides c))
(define (conflict-base c) (unless (conflict? c) (assertion-violation 'conflicts:conflict-base "not a conflict" c)) (%conflict-base c))
(define (conflict-nested? c) (unless (conflict? c) (assertion-violation 'conflicts:conflict-nested? "not a conflict" c)) (%conflict-nested? c))

(hooks:define-hook parsers
  "Procedures of a document, a start and an end, returning the conflicts that start in that range, by depth; a conflict that overlaps one an earlier entry found is left out.")

(hooks:define-hook file-checks
  "Procedures of a buffer that return #t when the version control system holding its file calls it conflicted; called in a task, so they may pause.")

(hooks:define-hook resolved
  "Called with a conflicted buffer after a save that leaves it with no conflict, while conflicts:mark-resolved? holds.")

(options:define-option auto-leave? #t boolean? "Whether conflicts:mode turns off when the last conflict is resolved.")

(options:define-option mark-resolved? #t boolean? "Whether a save that leaves a conflicted buffer with no conflict calls conflicts:resolved.")

(tables:define-table keymap "Keys of conflicts:mode, smerge's, after C-c ^.")

(tables:define-table repeat-keymap "Keys that go on after a key of conflicts:keymap, without the prefix.")

(tables:define-table empty-prefix-keymap
  "Bound to C-c ^ everywhere, so a key after it outside conflicts:mode is undefined rather than typed.")

(define-record-type %state
  (sealed #t)
  (fields (mutable marked?) (mutable version) (mutable conflicts))
  (protocol (lambda (new) (lambda () (new #f #f '())))))

(define %states (make-weak-eq-hashtable))

(define (%state-of b)
  (or (eq-hashtable-ref %states b #f)
      (let ([st (make-%state)]) (eq-hashtable-set! %states b st) st)))

(define (%marked? b) (let ([st (eq-hashtable-ref %states b #f)]) (and st (%state-marked? st))))

;; The plugin turns the mode on and off as a buffer's conflicts come and
;; go; only the user turning it off unmarks the buffer.
(define %following (make-thread-parameter #f))

(define (%mode-changed on?)
  (unless (%following)
    (let ([b (buffers:current)])
      (when b (%state-marked?-set! (%state-of b) on?)))))

(modes:define-minor-mode mode
  "Whether the buffer's conflicts are drawn with buttons and resolved with the keys after C-c ^."
  (lighter "Conflicts")
  (keymap keymap)
  (on-change %mode-changed))

(define (%mode-on? b) (and (buffers:live? b) (buffers:with-buffer b (mode))))

(define (%set-mode! b on?)
  (unless (eq? on? (%mode-on? b))
    (parameterize ([%following #t])
      (call-as-owner %self (lambda () (buffers:with-buffer b (options:set-local! mode on?))))))
  (%draw! b))

;; Lines are read by their first characters, so a conflicted buffer of
;; many lines is cheap to read again.
(define (%last-line doc) (document:line doc (fx- (document:length doc) 1)))

(define (%line-start doc line)
  (let ([p (document:line-start doc line)])
    (if (and (fx< p (document:length doc)) (document:node? (document:token doc p))) (fx+ p 1) p)))

(define (%line-end doc line)
  (if (fx< line (%last-line doc)) (document:line-start doc (fx+ line 1)) (fx- (document:length doc) 1)))

;; The marker's length and its label, when LINE is a marker of CHAR, of
;; SIZE characters when SIZE is given.
(define (%marker doc line char size)
  (let ([s (%line-start doc line)] [e (%line-end doc line)])
    (let count ([p s])
      (if (and (fx< p e) (eqv? (document:token doc p) char))
          (count (fx+ p 1))
          (let ([n (fx- p s)])
            (and (fx>= n 7) (or (not size) (fx= n size))
                 (or (fx= p e) (memv (document:token doc p) '(#\space #\newline)))
                 (let* ([text-end (if (and (fx> e p) (eqv? (document:token doc (fx- e 1)) #\newline)) (fx- e 1) e)])
                   (cons n (if (fx< p text-end) (document:text doc (fx+ p 1) text-end) "")))))))))

(define (%git-markers doc start end)
  (let ([last (%last-line doc)])
    (let loop ([line (document:line doc start)] [acc '()])
      (if (or (fx> line last) (fx>= (%line-start doc line) end))
          (reverse acc)
          (let ([m (and (fx>= (%line-start doc line) start) (%marker doc line #\< #f))])
            (let ([found (and m (%read-conflict doc line (car m) (cdr m) last))])
              (if found
                  (loop (cdr found) (cons (car found) acc))
                  (loop (fx+ line 1) acc))))))))

;; The conflict starting at FIRST and the line after it, or #f when no
;; end marker closes it; a begin marker inside makes the region a nested
;; conflict, which ends at the end marker that closes the outer one.
(define (%read-conflict doc first size label last)
  (let ([text (lambda (s e) (document:text doc s e))] [upper-start (%line-end doc first)])
    (let scan ([line (fx+ first 1)] [upper-end #f] [base #f] [base-start #f] [base-end #f] [lower-start #f])
      (and (fx<= line last)
           (let ([s (%line-start doc line)] [e (%line-end doc line)])
             (cond
               [(%marker doc line #\< size)
                (let deeper ([line (fx+ line 1)] [depth 1])
                  (and (fx<= line last)
                       (cond
                         [(%marker doc line #\< size) (deeper (fx+ line 1) (fx+ depth 1))]
                         [(%marker doc line #\> size)
                          (if (fx= depth 0)
                              (cons (nested-conflict (%line-start doc first) (%line-end doc line)) (fx+ line 1))
                              (deeper (fx+ line 1) (fx- depth 1)))]
                         [else (deeper (fx+ line 1) depth)])))]
               [(and (not upper-end) (%marker doc line #\| size))
                => (lambda (m) (scan (fx+ line 1) s (cdr m) e #f #f))]
               [(and (not lower-start) (%marker doc line #\= size))
                (scan (fx+ line 1) (or upper-end s) base base-start (and base-start s) e)]
               [(and lower-start (%marker doc line #\> size))
                => (lambda (m)
                     (cons (conflict (%line-start doc first) e
                                     (list (side label (text upper-start (or upper-end lower-start)) upper-start (or upper-end lower-start))
                                           (side (cdr m) (text lower-start s) lower-start s))
                                     (and base-start (side base (text base-start base-end) base-start base-end)))
                           (fx+ line 1)))]
               [else (scan (fx+ line 1) upper-end base base-start base-end lower-start)]))))))

(define (%overlaps? a b) (and (fx< (%conflict-start a) (%conflict-end b)) (fx< (%conflict-start b) (%conflict-end a))))

(define (%parse doc start end)
  (fold-left
    (lambda (found parser)
      (let ([more (guard (c [(not (cancelled? c)) (report c) '()]) (parser doc start end))])
        (append found (filter (lambda (c) (and (conflict? c) (not (exists (lambda (f) (%overlaps? c f)) found)))) more))))
    '()
    (hooks:entries parsers)))

(define (%sorted cs) (list-sort (lambda (a b) (fx< (%conflict-start a) (%conflict-start b))) cs))

(define (%shifted c d)
  (let ([side* (lambda (x) (and x (%make-side (%side-label x) (%side-text x) (and (%side-start x) (fx+ (%side-start x) d))
                                              (and (%side-end x) (fx+ (%side-end x) d)))))])
    (%make-conflict (fx+ (%conflict-start c) d) (fx+ (%conflict-end c) d) (map side* (%conflict-sides c)) (side* (%conflict-base c))
                    (%conflict-nested? c))))

;; As the design reads a conflicted buffer after each edit: the conflicts
;; the edits did not touch are kept, moved with the text, and only the
;; lines from the first edited one to the last are read again; a conflict
;; read there that runs past them replaces the ones it overlaps.
(define (%reparse doc conflicts edits)
  (let loop ([es edits] [kept conflicts] [lo #f] [hi #f])
    (if (null? es)
        (if lo
            (let* ([from (%line-start doc (document:line doc lo))]
                   [to (%line-end doc (document:line doc (fxmin hi (fx- (document:length doc) 1))))]
                   [found (%parse doc from (fxmax to (fx+ from 1)))])
              (%sorted (append (filter (lambda (k) (not (exists (lambda (f) (%overlaps? k f)) found))) kept) found)))
            kept)
        (let* ([e (car es)] [s (buffers:edit-start e)] [r (buffers:piece-length (buffers:edit-removed e))]
               [i (buffers:piece-length (buffers:edit-inserted e))]
               [moved (lambda (p) (cond [(fx< p s) p] [(fx>= p (fx+ s r)) (fx+ p (fx- i r))] [else s]))]
               [touched (filter (lambda (c) (not (or (fx<= (%conflict-end c) s) (fx> (%conflict-start c) (fx+ s r))))) kept)])
          (loop (cdr es)
                (map (lambda (c) (if (fx<= (%conflict-end c) s) c (%shifted c (fx- i r))))
                     (filter (lambda (c) (not (memq c touched))) kept))
                (fold-left fxmin (if lo (fxmin (moved lo) s) s) (map (lambda (c) (moved (%conflict-start c))) touched))
                (fold-left fxmax (if hi (fxmax (moved hi) (fx+ s i)) (fx+ s i)) (map (lambda (c) (moved (%conflict-end c))) touched)))))))

(define (document-conflicts doc)
  (unless (document? doc) (assertion-violation 'conflicts:document-conflicts "not a document" doc))
  (filter (lambda (c) (not (%conflict-nested? c))) (%sorted (%parse doc 0 (document:length doc)))))

(define (conflicts buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'conflicts:conflicts "not a buffer" buffer))
  (let ([st (%state-of buffer)] [version (buffers:version buffer)])
    (unless (eqv? (%state-version st) version)
      (let* ([doc (buffers:document buffer)]
             [edits (and (%state-version st) (buffers:edits-since buffer (%state-version st)))])
        (%state-conflicts-set! st (if edits
                                      (%reparse doc (%state-conflicts st) edits)
                                      (%sorted (%parse doc 0 (document:length doc))))))
      (%state-version-set! st version))
    (filter (lambda (c) (not (%conflict-nested? c))) (%state-conflicts st))))

(define (%any-conflicts buffer) (conflicts buffer) (%state-conflicts (%state-of buffer)))

(define (conflict-at buffer position)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'conflicts:conflict-at "not a buffer" buffer))
  (%check-position 'conflicts:conflict-at position)
  (find (lambda (c) (and (fx<= (%conflict-start c) position) (fx< position (%conflict-end c)))) (conflicts buffer)))

;; As smerge-auto-leave: the mode goes when the last conflict does, and a
;; conflicted buffer turns it on again when one comes back, as by undo.
(define (%follow! b)
  (when (and (buffers:live? b) (%marked? b))
    (cond
      [(pair? (conflicts b)) (%set-mode! b #t)]
      [(buffers:with-buffer b (auto-leave?)) (%set-mode! b #f)]
      [else (%draw! b)])))

;; A point in the kept side keeps its place in that text, as deleting the
;; rest of the conflict around it does in smerge; any other point inside
;; the conflict goes to where it was.
(define (%replace! b c text kept)
  (let* ([start (%conflict-start c)]
         [inside (filter (lambda (v) (let ([p (views:point v)]) (and (fx>= p start) (fx< p (%conflict-end c))))) (views:showing b))]
         [places (map (lambda (v)
                        (let ([p (views:point v)])
                          (if (and kept (%side-start kept) (fx<= (%side-start kept) p) (fx<= p (%side-end kept)))
                              (fx+ start (fx- p (%side-start kept)))
                              start)))
                      inside)])
    (buffers:replace! b start (%conflict-end c) text)
    (for-each views:set-point! inside places)
    (%follow! b)))

(define (%check-conflict who c)
  (unless (and (conflict? c) (not (%conflict-nested? c))) (assertion-violation who "not a conflict" c)))

(define (keep! buffer c s)
  (unless (buffers:buffer? buffer) (assertion-violation 'conflicts:keep! "not a buffer" buffer))
  (%check-conflict 'conflicts:keep! c)
  (unless (or (memq s (%conflict-sides c)) (eq? s (%conflict-base c)))
    (assertion-violation 'conflicts:keep! "not a side of the conflict" s))
  (%replace! buffer c (%side-text s) s))

;; As smerge-keep-all.
(define (keep-all! buffer c)
  (unless (buffers:buffer? buffer) (assertion-violation 'conflicts:keep-all! "not a buffer" buffer))
  (%check-conflict 'conflicts:keep-all! c)
  (let ([sides (%conflict-sides c)] [base (%conflict-base c)])
    (%replace! buffer c (fold-right string-append ""
                                    (map %side-text (cons (car sides) (if base (cons base (cdr sides)) (cdr sides)))))
                #f)))

(define (keep-both! buffer c)
  (unless (buffers:buffer? buffer) (assertion-violation 'conflicts:keep-both! "not a buffer" buffer))
  (%check-conflict 'conflicts:keep-both! c)
  (%replace! buffer c (fold-right string-append "" (map %side-text (%conflict-sides c))) #f))

;; A button is clicked away from point, so a click acts where it lands.
(define (%place who)
  (let* ([e (keys:command-event)] [posn (and (keys:event? e) (keys:event-start e))])
    (if posn
        (values (views:posn-view posn) (views:posn-point posn))
        (let ([v (views:command-view who)]) (values v (views:point v))))))

(define (%conflict-here who)
  (let-values ([(view p) (%place who)])
    (let* ([b (views:buffer view)]
           [c (find (lambda (c) (and (fx<= (%conflict-start c) p) (fx< p (%conflict-end c)))) (%any-conflicts b))])
      (cond
        [(not c) (error who "Point not in conflict region")]
        [(%conflict-nested? c) (error who "There is a nested conflict")]
        [else (values view b p c)]))))

(define (%keep-side who pick)
  (let-values ([(view b p c) (%conflict-here who)])
    (keep! b c (pick c))))

(commands:define-command (keep-upper)
  "Keeps the upper side of the conflict at point, as smerge-keep-upper."
  (%keep-side 'conflicts:keep-upper (lambda (c) (car (%conflict-sides c)))))

(commands:define-command (keep-lower)
  "Keeps the lower side of the conflict at point, as smerge-keep-lower."
  (%keep-side 'conflicts:keep-lower (lambda (c) (car (last-pair (%conflict-sides c))))))

(commands:define-command (keep-base)
  "Keeps the base of the conflict at point, as smerge-keep-base."
  (%keep-side 'conflicts:keep-base (lambda (c) (or (%conflict-base c) (error 'conflicts:keep-base "No base")))))

(commands:define-command (keep-all)
  "Keeps every side of the conflict at point, upper, base and lower, as smerge-keep-all."
  (let-values ([(view b p c) (%conflict-here 'conflicts:keep-all)])
    (keep-all! b c)))

(commands:define-command (keep-both)
  "Keeps the upper side, then the lower, of the conflict at point, without the base."
  (let-values ([(view b p c) (%conflict-here 'conflicts:keep-both)])
    (keep-both! b c)))

(define (%side-holding c p)
  (find (lambda (s) (and (%side-start s) (fx<= (%side-start s) p) (fx< p (%side-end s))))
        (let ([sides (%conflict-sides c)]) (if (%conflict-base c) (cons (%conflict-base c) sides) sides))))

(define (side-at c position)
  (%check-conflict 'conflicts:side-at c)
  (%check-position 'conflicts:side-at position)
  (%side-holding c position))

(commands:define-command (keep-current)
  "Keeps the side of the conflict that point is in, as smerge-keep-current."
  (let-values ([(view b p c) (%conflict-here 'conflicts:keep-current)])
    (keep! b c (or (%side-holding c p) (error 'conflicts:keep-current "Not inside a version")))))

(define (%text-end doc) (fx- (document:length doc) 1))

;; As easy-mmode's navigation, which smerge's is.
(define (%next! who view n)
  (let* ([b (views:buffer view)] [p (views:point view)] [starts (map %conflict-start (%any-conflicts b))]
         [at? (memv p starts)] [ahead (filter (lambda (s) (fx>= s p)) starts)] [count (if at? (fx+ n 1) n)])
    (cond
      [(fx>= (length ahead) count) (views:set-point! view (list-ref ahead (fx- count 1)))]
      [at? (views:set-point! view (%text-end (buffers:document b)))]
      [else (error who "No next conflict")])))

(define (%first-line-end doc start)
  (let ([line (document:line doc start)])
    (if (fx< line (document:line doc (%text-end doc))) (document:line-start doc (fx+ line 1)) (%text-end doc))))

(define (%previous! who view n)
  (let* ([b (views:buffer view)] [doc (buffers:document b)] [p (views:point view)]
         [starts (map %conflict-start (%any-conflicts b))]
         [inside (find (lambda (s) (and (fx< s p) (fx< p (%first-line-end doc s)))) starts)]
         [p (if inside (begin (views:set-point! view inside) inside) p)]
         [n (if inside (fx- n 1) n)]
         [behind (reverse (filter (lambda (s) (fx< s p)) starts))])
    (cond
      [(fx= n 0) (void)]
      [(fx>= (length behind) n) (views:set-point! view (list-ref behind (fx- n 1)))]
      [else (error who "No previous conflict")])))

(commands:define-command (next [n (commands:prefix-number)])
  "Moves point to the Nth next conflict's first marker, as smerge-next."
  (let ([view (views:command-view 'conflicts:next)])
    (if (< n 0) (%previous! 'conflicts:next view (- n)) (%next! 'conflicts:next view n))))

(commands:define-command (previous [n (commands:prefix-number)])
  "Moves point to the Nth previous conflict's first marker, as smerge-prev."
  (let ([view (views:command-view 'conflicts:previous)])
    (if (< n 0) (%next! 'conflicts:previous view (- n)) (%previous! 'conflicts:previous view n))))

;; As smerge-combine-with-next.
(commands:define-command (combine-with-next)
  "Joins the conflict at point with the next one, the text between them going into every side."
  (let-values ([(view b p c) (%conflict-here 'conflicts:combine-with-next)])
    (let ([next (find (lambda (n) (fx>= (%conflict-start n) (%conflict-end c))) (conflicts b))]
          [doc (buffers:document b)])
      (unless (and next (fx= (length (%conflict-sides c)) (length (%conflict-sides next))) (%side-start (car (%conflict-sides c))))
        (error 'conflicts:combine-with-next "No next conflict"))
      (let* ([between (document:text doc (%conflict-end c) (%conflict-start next))]
             [text (lambda (s e) (document:text doc s e))]
             [joined (lambda (a b) (string-append (%side-text a) between (%side-text b)))]
             [sides (%conflict-sides c)] [base (%conflict-base c)]
             [upper (car sides)] [lower (car (last-pair sides))])
        (buffers:replace! b (%conflict-start c) (%conflict-end next)
          (string-append
            (text (%conflict-start c) (%side-start upper))
            (joined upper (car (%conflict-sides next)))
            (if base
                (string-append (text (%side-end upper) (%side-start base))
                               (if (%conflict-base next) (joined base (%conflict-base next)) (string-append (%side-text base) between)))
                "")
            (text (if base (%side-end base) (%side-end upper)) (%side-start lower))
            (joined lower (car (last-pair (%conflict-sides next))))
            (text (%side-end lower) (%conflict-end c))))
        (views:set-point! view (%conflict-start c))
        (%follow! b)))))


(buffers:define-layer %faces)

(tables:define-table upper-button-keymap "Keys at a conflict's Keep button for its upper side.")
(tables:define-table lower-button-keymap "Keys at a conflict's Keep button for its lower side.")
(tables:define-table both-button-keymap "Keys at a conflict's Keep both button.")
(tables:define-table base-button-keymap "Keys at a conflict's Keep base button.")
(tables:define-table merge-view-button-keymap "Keys at a conflict's Merge view button.")

(define (%button keymap label)
  (haml (:button.ui-button ([type "button"] [tabindex "-1"] [data-keymap (views:keymap-mark keymap)]) label)))

(define (%draw-buttons node view)
  (haml (:div.conflicts-buttons
          (%button upper-button-keymap (string-append "Keep " (document:node-attribute node 'upper "upper")))
          (%button lower-button-keymap (string-append "Keep " (document:node-attribute node 'lower "lower")))
          (%button both-button-keymap "Keep both")
          (when (document:node-attribute node 'base #f) (%button base-button-keymap "Keep base"))
          (%button merge-view-button-keymap "Merge view"))))

(buffers:define-kind %buttons (content atom) (draw %draw-buttons))

(define (%named label fallback) (if (string=? label "") fallback label))

(define (%conflict-spans c)
  (let* ([sides (%conflict-sides c)] [base (%conflict-base c)]
         [face (lambda (s e f) (if (fx< s e) (list (list s e (list (cons 'face f)))) '()))]
         [side-span (lambda (s f) (face (%side-start s) (%side-end s) f))]
         [upper (car sides)] [lower (car (last-pair sides))]
         [ordered (append (list upper) (if base (list base) '()) (cdr sides))])
    (cons (list (%conflict-start c) (%conflict-start c)
                (list (cons 'before (%buttons (list (cons 'upper (%named (%side-label upper) "upper"))
                                                    (cons 'lower (%named (%side-label lower) "lower"))
                                                    (cons 'base (and base #t)))))))
          (append
            (side-span upper "conflicts.upper")
            (if base (side-span base "conflicts.base") '())
            (apply append (map (lambda (s) (side-span s "conflicts.lower")) (cdr sides)))
            (let loop ([at (%conflict-start c)] [ss ordered] [acc '()])
              (if (null? ss)
                  (reverse (append (reverse (face at (%conflict-end c) "conflicts.markers")) acc))
                  (loop (%side-end (car ss)) (cdr ss) (append (reverse (face at (%side-start (car ss)) "conflicts.markers")) acc))))))))

(define (%draw! b)
  (when (buffers:live? b)
    (buffers:set-spans! (buffers:layer b %faces) 0 (document:length (buffers:document b))
      (if (%mode-on? b)
          (apply append (map %conflict-spans (filter (lambda (c) (%side-start (car (%conflict-sides c)))) (conflicts b))))
          '()))))


(define-enumeration layout (side-by-side stacked) %layouts)

(options:define-option merge-view-layout (layout side-by-side)
  (lambda (v) (and (memq v (enum-set->list (enum-set-universe (%layouts)))) #t))
  "How the merge view's sides stand above the file: side-by-side or stacked.")

(options:define-option show-base? #t boolean? "Whether the merge view shows the base when the conflicts have one.")

(hooks:define-hook merge-view-started "Called with the file buffer after the merge view shows.")

(hooks:define-hook merge-view-ended "Called with the file buffer after the merge view ends.")

(tables:define-table merge-view-keymap "Keys of conflicts:merge-view-mode, in the file buffer while its merge view is shown.")

(tables:define-table merge-side-keymap "Keys of conflicts:merge-side-mode, in a side's buffer of a merge view.")

(tables:define-table take-button-keymap "Keys at a side's Take button in a merge view.")

(modes:define-minor-mode merge-view-mode
  "Whether the buffer is the result of a merge view, its keys after C-c ^ moving every view and taking sides."
  (lighter "Merge")
  (keymap merge-view-keymap)
  (depth -10))

(modes:define-minor-mode merge-side-mode
  "Whether the buffer is a side of a merge view."
  (keymap merge-side-keymap))

(define-record-type %region
  (sealed #t)
  (fields text start end lines))

(define-record-type %merge
  (sealed #t)
  (fields result sides base regions (mutable sides-view) (mutable base-view) zoomed))

(define %merges (make-weak-eq-hashtable))

(define (%merge-of b) (eq-hashtable-ref %merges b #f))

(define (%side-merge b)
  (find (lambda (m) (or (memq b (%merge-sides m)) (eq? b (%merge-base m)))) (vector->list (hashtable-values %merges))))

(define (%range r) (values (buffers:anchor-position (%region-start r)) (buffers:anchor-position (%region-end r))))

(define (%index-of x l) (let loop ([l l] [i 0]) (cond [(null? l) #f] [(eq? (car l) x) i] [else (loop (cdr l) (fx+ i 1))])))

(define (%merge-buffers m) (append (%merge-sides m) (if (%merge-base m) (list (%merge-base m)) '())))

(define (%line-texts text)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length text)) (reverse (if (fx< start i) (cons (substring text start i) acc) acc))]
      [(char=? (string-ref text i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring text start (fx+ i 1)) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%line-count text) (length (%line-texts text)))

;; As smerge-ediff writes its buffers.
(define (%side-text-of b cs pick)
  (let ([doc (buffers:document b)])
    (let loop ([cs cs] [at 0] [line 1] [acc '()] [lines '()])
      (if (null? cs)
          (values (fold-right string-append "" (reverse (cons (document:text doc at (%text-end doc)) acc))) (reverse lines))
          (let* ([c (car cs)] [before (document:text doc at (%conflict-start c))] [t (%side-text (pick c))]
                 [first (fx+ line (%line-count before))])
            (loop (cdr cs) (%conflict-end c) (fx+ first (%line-count t)) (cons* t before acc)
                  (cons (cons first (fx+ first (%line-count t))) lines)))))))

(define (%side-name b label) (buffers:free-name (string-append "*merge: " (buffers:name b) " " label "*")))

(define (%make-side-buffer b name text)
  (let ([side (buffers:make name text)])
    (modes:set-major-mode (modes:major-mode b) side)
    (buffers:set-read-only! side #t)
    (call-as-owner %self (lambda () (buffers:with-buffer side (options:set-local! merge-side-mode #t))))
    side))

(define (%resolved? m r)
  (let-values ([(s e) (%range r)])
    (not (exists (lambda (c) (fx= (%conflict-start c) s)) (conflicts (%merge-result m))))))

(buffers:define-layer %side-faces)

(define (%draw-take node view)
  (haml (:div.conflicts-buttons (%button take-button-keymap "Take"))))

(buffers:define-kind %take (content atom) (draw %draw-take))

(define (%draw-sides! m)
  (for-each
    (lambda (side face)
      (when (buffers:live? side)
        (let ([doc (buffers:document side)] [index (%index-of side (%merge-buffers m))])
          (buffers:set-spans! (buffers:layer side %side-faces) 0 (document:length doc)
            (apply append
              (map (lambda (r)
                     (let* ([lines (list-ref (%region-lines r) index)]
                            [s (document:line-start doc (car lines))]
                            [e (if (fx<= (cdr lines) (document:line doc (%text-end doc))) (document:line-start doc (cdr lines)) (%text-end doc))])
                       (cons (list s s (list (cons 'before (%take '()))))
                             (if (or (%resolved? m r) (fx= s e)) '() (list (list s e (list (cons 'face face))))))))
                   (%merge-regions m)))))))
    (%merge-buffers m)
    (append (list "conflicts.upper") (map (lambda (side) "conflicts.lower") (cdr (%merge-sides m)))
            (if (%merge-base m) (list "conflicts.base") '()))))

(define (%alone-in-region? v)
  (let ([region (layout:region-of v)])
    (null? (filter (lambda (w) (and (not (eq? w v)) (eq? (layout:region-of w) region))) (layout:views)))))

(define (%place-sides! m)
  (let* ([sides (%merge-sides m)]
         [first (layout:display-buffer (car sides)
                  (layout-split:display-at-side (layout:direction up) 10 1/2 '((unsplittable . #t) (dedicated . #t))))]
         [direction (if (eq? (buffers:with-buffer (%merge-result m) (merge-view-layout)) 'stacked) 'column 'row)])
    (let loop ([v first] [rest (cdr sides)])
      (unless (null? rest)
        (loop (layout-split:split-view! v direction (car rest)) (cdr rest))))
    (%merge-sides-view-set! m first)))

(define (%place-base! m)
  (when (%merge-base m)
    (%merge-base-view-set! m
      (layout:display-buffer (%merge-base m)
        (layout-split:display-at-side (layout:direction right) 5 1/3 '((unsplittable . #t) (dedicated . #t)))))))

(define (%region-at m p)
  (find (lambda (r) (let-values ([(s e) (%range r)]) (and (fx<= s p) (fx< p (fxmax e (fx+ s 1)))))) (%merge-regions m)))

(define (%merge-message)
  (ask:message "Merge view: C-c ^ u or l takes a side, + both, n and p move, q ends"))

(commands:define-command (merge-view)
  "Shows the buffer's conflicts as a 3-way merge: each side's whole text above the buffer, the base beside it, the buffer itself the result."
  (let* ([view (views:command-view 'conflicts:merge-view)] [b (views:buffer view)] [cs (conflicts b)])
    (when (null? cs) (error 'conflicts:merge-view "No conflicts"))
    (unless (%merge-of b)
      (let* ([count (fold-left fxmin (length (%conflict-sides (car cs))) (map (lambda (c) (length (%conflict-sides c))) cs))]
             [with-base? (and (for-all %conflict-base cs) (buffers:with-buffer b (show-base?)))]
             [doc (buffers:document b)]
             [build (lambda (pick label)
                      (let-values ([(text lines) (%side-text-of b cs pick)])
                        (cons (%make-side-buffer b (%side-name b label) text) lines)))]
             [built (let loop ([i 0] [acc '()])
                      (if (fx= i count)
                          (reverse acc)
                          (loop (fx+ i 1)
                                (cons (build (lambda (c) (list-ref (%conflict-sides c) i))
                                             (%named (%side-label (list-ref (%conflict-sides (car cs)) i)) (number->string (fx+ i 1))))
                                      acc))))]
             [base (and with-base? (build %conflict-base (%named (%side-label (%conflict-base (car cs))) "base")))]
             [all (append built (if base (list base) '()))]
             [regions (let loop ([cs cs] [k 0] [acc '()])
                        (if (null? cs)
                            (reverse acc)
                            (let ([c (car cs)])
                              (loop (cdr cs) (fx+ k 1)
                                    (cons (make-%region (document:text doc (%conflict-start c) (%conflict-end c))
                                                        (buffers:anchor b (%conflict-start c)) (buffers:anchor-after b (%conflict-end c))
                                                        (map (lambda (x) (list-ref (cdr x) k)) all))
                                          acc)))))]
             [zoom? (and (not (eq? (layout:zoomed-view) view)) (not (%alone-in-region? view)))]
             [m (make-%merge b (map car built) (and base (car base)) regions #f #f (and zoom? view))])
        (layout:select! view)
        (when zoom? (layout:zoom #f))
        (eq-hashtable-set! %merges b m)
        (%place-sides! m)
        (%place-base! m)
        (layout:select! view)
        (call-as-owner %self (lambda () (buffers:with-buffer b (options:set-local! merge-view-mode #t))))
        (%draw-sides! m)
        (let ([r (or (%region-at m (views:point view)) (car regions))])
          (%align! m r))
        (merge-view-started b)))
    (%merge-message)))

(define (%align! m r)
  (let ([place (lambda (v p) (views:set-point! v p) (views:scroll-to! v p (views:align center)))]
        [buffers (%merge-buffers m)])
    (let-values ([(s e) (%range r)])
      (for-each (lambda (v) (place v s)) (views:showing (%merge-result m))))
    (for-each
      (lambda (side lines)
        (when (buffers:live? side)
          (let ([p (document:line-start (buffers:document side) (car lines))])
            (for-each (lambda (v) (place v p)) (views:showing side)))))
      buffers (%region-lines r))))

(define (%merge-here who)
  (let* ([v (views:command-view who)] [b (views:buffer v)] [m (or (%merge-of b) (%side-merge b))])
    (unless m (error who "No merge view here"))
    (values v b m)))

(define (%current-region m v b)
  (if (eq? b (%merge-result m))
      (%region-at m (views:point v))
      (let ([index (%index-of b (%merge-buffers m))]
            [line (document:line (buffers:document b) (views:point v))])
        (find (lambda (r) (let ([lines (list-ref (%region-lines r) index)]) (and (fx<= (car lines) line) (fx< line (fxmax (cdr lines) (fx+ (car lines) 1))))))
              (%merge-regions m)))))

(define (%move! who forward?)
  (let-values ([(v b m) (%merge-here who)])
    (let* ([index (and (not (eq? b (%merge-result m))) (%index-of b (%merge-buffers m)))]
           [key (lambda (r) (if index (car (list-ref (%region-lines r) index)) (let-values ([(s e) (%range r)]) s)))]
           [here (if index (document:line (buffers:document b) (views:point v)) (views:point v))]
           [target (if forward?
                       (find (lambda (r) (fx> (key r) here)) (%merge-regions m))
                       (let ([before (filter (lambda (r) (fx< (key r) here)) (%merge-regions m))]) (and (pair? before) (car (last-pair before)))))])
      (unless target (error who (if forward? "No next conflict" "No previous conflict")))
      (%align! m target))))

(commands:define-command (merge-next)
  "Moves every view of the merge view to the next conflict."
  (%move! 'conflicts:merge-next #t))

(commands:define-command (merge-previous)
  "Moves every view of the merge view to the previous conflict."
  (%move! 'conflicts:merge-previous #f))

(define (%take! who text-of)
  (let-values ([(v b m) (%merge-here who)])
    (let ([r (or (%current-region m v b) (error who "Point not in conflict region"))])
      (let-values ([(s e) (%range r)])
        (buffers:replace! (%merge-result m) s e (text-of m r))
        (%follow! (%merge-result m))
        (%draw-sides! m)))))

(define (%region-side-text m r side)
  (let* ([index (%index-of side (%merge-buffers m))]
         [lines (list-ref (%region-lines r) index)] [doc (buffers:document side)]
         [last (document:line doc (%text-end doc))])
    (document:text doc (document:line-start doc (car lines))
                   (if (fx<= (cdr lines) last) (document:line-start doc (cdr lines)) (%text-end doc)))))

(define (%take-side who pick)
  (%take! who (lambda (m r) (%region-side-text m r (pick m)))))

(commands:define-command (merge-take-upper)
  "Takes the upper side's text of the current conflict into the result, as Ediff's a; in a side of a merge of more sides, that side's."
  (let ([b (views:buffer (views:command-view 'conflicts:merge-take-upper))])
    (%take-side 'conflicts:merge-take-upper
      (lambda (m) (if (and (fx> (length (%merge-sides m)) 2) (memq b (%merge-sides m))) b (car (%merge-sides m)))))))

(commands:define-command (merge-take-lower)
  "Takes the lower side's text of the current conflict into the result, as Ediff's b."
  (%take-side 'conflicts:merge-take-lower (lambda (m) (car (last-pair (%merge-sides m))))))

(commands:define-command (merge-take-both)
  "Takes both sides of the current conflict into the result, upper then lower, as Ediff's +."
  (%take! 'conflicts:merge-take-both
    (lambda (m r) (fold-right string-append "" (map (lambda (side) (%region-side-text m r side)) (%merge-sides m))))))

(commands:define-command (merge-take-this)
  "Takes the side whose Take button was clicked into the result."
  (let-values ([(view p) (%place 'conflicts:merge-take-this)])
    (let ([side (views:buffer view)])
      (unless (%side-merge side) (error 'conflicts:merge-take-this "No merge view here"))
      (views:set-point! view p)
      (%take! 'conflicts:merge-take-this (lambda (m r) (%region-side-text m r side))))))

(commands:define-command (merge-restore)
  "Puts the current conflict back in the result as it was when the merge view opened, as Ediff's r."
  (%take! 'conflicts:merge-restore (lambda (m r) (%region-text r))))

(commands:define-command (merge-toggle-split)
  "Stands the merge view's sides side by side, or stacked, the other way, as Ediff's |."
  (let-values ([(v b m) (%merge-here 'conflicts:merge-toggle-split)])
    (let* ([atom (layout:view-node (%merge-sides-view m))] [doc (buffers:document layout:buffer)]
           [split (document:enclosing doc (document:node-start atom))])
      (layout:set-part-attribute! split 'direction
        (if (eq? (document:node-attribute split 'direction 'row) 'row) 'column 'row)))))

(commands:define-command (merge-toggle-base)
  "Removes the base's region from the merge view, or places it again, as Ediff's /."
  (let-values ([(v b m) (%merge-here 'conflicts:merge-toggle-base)])
    (unless (%merge-base m) (error 'conflicts:merge-toggle-base "No base"))
    (let ([shown (%merge-base-view m)])
      (if (and shown (memq shown (layout:views)))
          (begin (layout:delete-part! (layout:region-of shown)) (%merge-base-view-set! m #f))
          (let ([selected (layout:selected-view)]) (%place-base! m) (layout:select! selected))))))

(define (%end! m)
  (let ([b (%merge-result m)])
    (eq-hashtable-delete! %merges b)
    (for-each (lambda (v) (when (and v (memq v (layout:views)) (layout:region-of v)) (layout:delete-part! (layout:region-of v))))
              (list (%merge-sides-view m) (%merge-base-view m)))
    (for-each (lambda (side) (when (buffers:live? side) (buffers:kill! side))) (%merge-buffers m))
    (when (buffers:live? b)
      (when (and (%merge-zoomed m) (eq? (layout:zoomed-view) (%merge-zoomed m)))
        (layout:zoom #f))
      (call-as-owner %self (lambda () (buffers:with-buffer b (options:set-local! merge-view-mode #f))))
      (let ([v (find (lambda (v) (eq? (views:buffer v) b)) (layout:views))])
        (when v (layout:select! v))))
    (merge-view-ended b)))

(commands:define-command (merge-quit)
  "Ends the merge view, asking to save the file when it is modified; n keeps the result unsaved."
  (let-values ([(v b m) (%merge-here 'conflicts:merge-quit)])
    (let ([result (%merge-result m)])
      (when (and (buffers:modified? result)
                 (ask:y-or-n? (string-append "Conflict resolution finished; save " (buffers:name result) "? ")))
        (files:save-buffer result))
      (%end! m))))

(define (%result-killed b)
  (let ([m (%merge-of b)])
    (when m (%end! m))))


(define (%point-of b) (views:last-point b))

(define (%unmoved? b at)
  (let ([now (%point-of b)])
    (or (eqv? now at) (and (not at) (or (not now) (fx<= now 1))))))

(define (%go-to-first! b)
  (let ([first (and (pair? (conflicts b)) (%conflict-start (car (conflicts b))))])
    (when first
      (for-each (lambda (v) (views:set-point! v first)) (views:showing b))
      (views:set-last-point! b first))))

(define (%announce! b)
  (ask:message (string-append "There are unresolved conflicts in " (or (files:path b) (buffers:name b)))))

(define (%conflicted? b)
  (exists (lambda (check) (guard (c [(not (cancelled? c)) (report c) #f]) (check b))) (hooks:entries file-checks)))

(define (%check! b revert?)
  (let ([at (%point-of b)])
    (call-as-owner %self
      (lambda ()
        (spawn-task
          (lambda (restore)
            (let ([conflicted? (%conflicted? b)])
              (when (buffers:live? b)
                (let ([st (%state-of b)] [found? (pair? (conflicts b))] [was-on? (%mode-on? b)])
                  (cond
                    [(and conflicted? found?)
                     (%state-marked?-set! st #t)
                     (%set-mode! b #t)
                     (unless was-on?
                       (%announce! b)
                       (when (and (%unmoved? b at)
                                  (not (memv (%point-of b) (map %conflict-start (conflicts b)))))
                         (%go-to-first! b)))]
                    [(and revert? (not found?))
                     (%state-marked?-set! st #f)
                     (%set-mode! b #f)]
                    [else (%draw! b)]))))))))))

(define (%visited b) (when (files:path b) (%check! b #f)))

(define (%reverted b) (when (files:path b) (%check! b #t)))

(define (%saved b)
  (when (and (%marked? b) (null? (%any-conflicts b)))
    (%state-marked?-set! (%state-of b) #f)
    (%set-mode! b #f)
    (when (buffers:with-buffer b (mark-resolved?))
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (for-each (lambda (entry) (guard (c [(not (cancelled? c)) (report c)]) (entry b)))
                        (hooks:entries resolved)))))))))

(define (mark! buffer)
  (unless (buffers:buffer? buffer) (assertion-violation 'conflicts:mark! "not a buffer" buffer))
  (%state-marked?-set! (%state-of buffer) #t)
  (%follow! buffer))

(commands:define-command (start)
  "Marks the buffer conflicted, turns conflicts:mode on and moves to the first conflict, whatever the checks say."
  (let* ([view (views:command-view 'conflicts:start)] [b (views:buffer view)])
    (if (null? (conflicts b))
        (ask:message "No conflicts")
        (begin
          (mark! b)
          (views:set-point! view (%conflict-start (car (conflicts b))))))))

(define %edited (make-weak-eq-hashtable))

(define (%edited! b edit) (when (or (%marked? b) (%merge-of b)) (eq-hashtable-set! %edited b #t)))

(define (%follow-edited ended)
  (let ([bs (vector->list (hashtable-keys %edited))])
    (hashtable-clear! %edited)
    (for-each (lambda (b) (%follow! b) (let ([m (%merge-of b)]) (when m (%draw-sides! m)))) bs))
  (ended))

(for-each
  (lambda (k) (keys:bind! keymap (string-append "C-c ^ " (car k)) (cdr k)) (keys:bind! repeat-keymap (car k) (cdr k)))
  (list (cons "n" next) (cons "p" previous) (cons "u" keep-upper) (cons "m" keep-upper) (cons "l" keep-lower)
        (cons "o" keep-lower) (cons "b" keep-base) (cons "a" keep-all) (cons "RET" keep-current) (cons "C" combine-with-next)))
(keys:bind! keymap "C-c ^ E" merge-view)
(keys:bind! keys:global "C-c ^" empty-prefix-keymap)
(for-each (lambda (k) (keys:bind! merge-view-keymap (string-append "C-c ^ " (car k)) (cdr k)))
  (list (cons "n" merge-next) (cons "p" merge-previous) (cons "+" merge-take-both) (cons "r" merge-restore)
        (cons "|" merge-toggle-split) (cons "/" merge-toggle-base) (cons "q" merge-quit)))
(for-each (lambda (k) (keys:bind! merge-side-keymap (car k) (cdr k)))
  (list (cons "n" merge-next) (cons "p" merge-previous) (cons "a" merge-take-upper) (cons "b" merge-take-lower)
        (cons "+" merge-take-both) (cons "r" merge-restore) (cons "|" merge-toggle-split) (cons "/" merge-toggle-base)
        (cons "q" merge-quit)))
(tables:set! keys:repeat-keymaps repeat-keymap)

(for-each
  (lambda (k command)
    (keys:bind! k "<mouse-1>" command)
    (keys:bind! k "<down-mouse-1>" keys:ignore)
    (keys:bind! k "<drag-mouse-1>" keys:ignore))
  (list upper-button-keymap lower-button-keymap both-button-keymap base-button-keymap merge-view-button-keymap take-button-keymap)
  (list keep-upper keep-lower keep-both keep-base merge-view merge-take-this))

(hooks:add! parsers %git-markers)
(hooks:add! files:after-visit %visited)
(hooks:add! files:after-revert %reverted)
(hooks:add! files:after-save %saved)
(hooks:add! buffers:after-edit %edited!)
(hooks:add! buffers:killed %result-killed)
(advice-add! batch-ended %follow-edited)
(tables:set! web:stylesheets 'conflicts "conflicts/conflicts.css")

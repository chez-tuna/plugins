#!tuna
(import (search) (buffers) (document) (views) (keys) (commands) (editing) (syntax) (kill-ring) (minibuffer)
        (jump-history) (faces) (web) (hooks) (options) (tables) (timers))

(define %self (current-owner))

(options:define-option default-style search:literal search:style?
  "The style C-s and C-r start with.")

(options:define-option lazy-highlight 'selected (lambda (v) (memq v '(none selected all)))
  "Where a search highlights its matches other than the current one: none, selected or all.")

(options:define-option lazy-highlight-delay 0.25 (lambda (v) (and (real? v) (>= v 0)))
  "Seconds without a change before a search shorter than isearch:lazy-highlight-no-delay-length characters highlights its other matches.")

(options:define-option lazy-highlight-no-delay-length 3 (lambda (v) (and (fixnum? v) (fx>= v 0)))
  "The length from which a search highlights at once.")

(options:define-option lazy-highlight-cleanup #t boolean?
  "Whether a search's highlights go when it ends; off, they stay in its view until the next search there or isearch:clear-highlights.")

(options:define-option lazy-count #f boolean?
  "Whether the prompt starts with the current match's number and the total.")

(options:define-option wrap 'pause (lambda (v) (memq v '(pause immediately never)))
  "What a search does past its last match: pause, immediately or never.")

(options:define-option repeat-on-direction-change #f boolean?
  "Whether turning a search around goes to another match.")

(options:define-option search-folds #t boolean?
  "Whether searches find matches in folds.")

(hooks:define-hook started "Called with a search after its first state.")

(hooks:define-hook updated "Called with a search after each key that changed it, and when its count arrives.")

(hooks:define-hook ended "Called with a search and whether it was cancelled, after its keymap and highlights are gone.")

(tables:define-table keymap "The keymap of a search, a temporary keymap of its client.")

(tables:define-table edit-keymap "Added to isearch:edit-string's prompt.")

(define fail 'isearch.fail)

;; A key that adds to the text makes it partial, so a word or symbol
;; search finds the words the text starts, as Emacs's lax search does
;; until a repeat.
(define-record-type %state
  (sealed #t)
  (fields text style case spaces filter folds? partial? direction match success? wrapped? overwrapped? error matched-length
          pending? (mutable query)))

(define-record-type (%search %new-search search?)
  (sealed #t)
  (fields view client origin folds-filter (mutable states) (mutable scan) (mutable scan-bounds) (mutable highlights)
          (mutable end-keymap)
          (mutable reading?) folds (mutable timer) (mutable note) (mutable ring-index) (mutable yanked?)
          (mutable yank-end) (mutable barrier) (mutable ended?)))

(define %searches (make-weak-eq-hashtable))

(define %lingering (make-weak-eq-hashtable))

(define (%top s) (car (%search-states s)))

(define (current client) (eq-hashtable-ref %searches client #f))

(define (%check who s)
  (unless (search? s) (assertion-violation who "not a search" s)))

(define (search-view s) (%check 'isearch:search-view s) (%search-view s))
(define (search-client s) (%check 'isearch:search-client s) (%search-client s))
(define (search-direction s) (%check 'isearch:search-direction s) (%state-direction (%top s)))
(define (search-match s) (%check 'isearch:search-match s) (%current-match (%top s)))
(define (search-origin s) (%check 'isearch:search-origin s) (buffers:anchor-position (%search-origin s)))
(define (search-scan s) (%check 'isearch:search-scan s) (%search-scan s))
(define (search-folds? s) (%check 'isearch:search-folds? s) (%state-folds? (%top s)))

(define (%buffer s) (views:buffer (%search-view s)))

;; A state's query is made once, so its finds and its scan share it, and a
;; state that keeps the text and its rules keeps the query.
(define (%query-of s state)
  (or (%state-query state)
      (let* ([q (%whole-query s state)] [q (if (%state-partial? state) (search:query-with-partial q) q)])
        (%state-query-set! state q)
        q)))

(define (%state-query-with state filter)
  (search:make-query (%state-text state) (%state-style state) (%state-case state) (%state-spaces state) filter))

(define (%whole-query s state)
  (%state-query-with state (if (%state-folds? state) (%state-filter state) (%search-folds-filter s))))

;; Made once per search, with the given query's own filter, so every
;; state's query has the same filter and its scan stays.
(define (%folds-filter view own)
  (if own
      (lambda (buffer start end) (and (own buffer start end) (not (%hidden? view start end))))
      (lambda (buffer start end) (not (%hidden? view start end)))))

;; A match is hidden when one fold holds all of it, as Emacs skips a match
;; only when all of it is invisible.
(define (%hidden? view start end)
  (exists (lambda (f) (and (< start (cdr f)) (<= end (cdr f)))) (views:folds-at view start)))

(define (match-hidden? view start end)
  (unless (views:view? view) (assertion-violation 'isearch:match-hidden? "not a view" view))
  (unless (and (fixnum? start) (fixnum? end) (fx<= 0 start end)) (assertion-violation 'isearch:match-hidden? "not a range" start end))
  (%hidden? view start end))

(define-record-type (%fold-opener %make-fold-opener fold-opener?)
  (sealed #t)
  (fields view (mutable opened)))

(define (make-fold-opener view)
  (unless (views:view? view) (assertion-violation 'isearch:make-fold-opener "not a view" view))
  (%make-fold-opener view '()))

(define (%check-opener who o m)
  (unless (fold-opener? o) (assertion-violation who "not a fold opener" o))
  (unless (or (not m) (search:match? m)) (assertion-violation who "neither a match nor #f" m)))

(define (fold-opener-show! o m)
  (%check-opener 'isearch:fold-opener-show! o m)
  (let-values ([(kept closed) (partition (lambda (f) (and m (<= (car f) (search:match-start m) (cdr f))))
                                         (%fold-opener-opened o))])
    (let ([v (%fold-opener-view o)])
      (for-each (lambda (f) (views:fold! v (car f) (cdr f))) closed)
      (%fold-opener-opened-set! o (if m
                                     (let ([folds (views:folds-at v (search:match-start m))])
                                       (unless (null? folds) (views:unfold! v (search:match-start m)))
                                       (append kept folds))
                                     '())))))

;; views:reveal! rather than unfold!, so a fold's maker records it open,
;; as Emacs's isearch-open-invisible tells an overlay's owner.
(define (fold-opener-finish! o m)
  (%check-opener 'isearch:fold-opener-finish! o m)
  (let ([v (%fold-opener-view o)] [opened (%fold-opener-opened o)])
    (%fold-opener-opened-set! o '())
    (unless (null? opened)
      (for-each (lambda (f) (views:fold! v (car f) (cdr f))) opened)
      (when m (views:reveal! v (search:match-start m) (search:match-end m))))))

;; Folds are a view's and a query knows no view, so the search's rule for
;; them is isearch:search-folds?, which each user of the query applies.
(define (search-query s)
  (%check 'isearch:search-query s)
  (let ([state (%top s)]) (%state-query-with state (%state-filter state))))

(define (%last-success s)
  (find (lambda (state) (and (%state-success? state) (not (%state-error state)))) (%search-states s)))

;; As Emacs's isearch-fail-pos: after a repeat fails, all of the text
;; fails, since the last state that matched has the same text.
(define (%fail-position s text)
  (let* ([last (%last-success s)] [good (if last (%state-text last) "")] [n (string-length good)])
    (if (and (< n (string-length text)) (string=? good (substring text 0 n))) n 0)))

(define (%folds-case? s state)
  (guard (c [(search:pattern-error? c) (not (eq? (%state-case state) (search:case exact)))])
    (search:query-caseless? (%query-of s state) (%buffer s))))

(define (%count-text s state)
  (let ([scan (%search-scan s)] [m (%state-match state)])
    (if (and scan m)
        (let ([i (search:scan-index scan (search:match-start m))])
          (format "~a/~a " (if i (+ i 1) "?") (if (search:scan-done? scan) (search:scan-count scan) "?")))
        "")))

(define (%head s state word)
  (let* ([failing? (not (or (%state-success? state) (string=? (%state-text state) "")))]
         [words (filter (lambda (w) (not (string=? w "")))
                        (list (if failing? "failing" "")
                              (if (%state-pending? state) "pending" "")
                              (cond [(%state-overwrapped? state) "overwrapped"] [(%state-wrapped? state) "wrapped"] [else ""])
                              (if (and failing? (not (%folds-case? s state))) "case-sensitive" "")
                              (string-downcase (search:style-description (%state-style state)))
                              word
                              (if (eq? (%state-direction state) 'backward) "backward" "")))]
         [head (apply string-append (map (lambda (w) (string-append w " ")) words))])
    (string-append (if (lazy-count) (%count-text s state) "")
                   (string (char-upcase (string-ref head 0))) (substring head 1 (- (string-length head) 1)) ": ")))

(define (prompt s)
  (%check 'isearch:prompt s)
  (let* ([state (%top s)] [text (%state-text state)]
         [matched (min (%state-matched-length state) (string-length text))]
         [error (%state-error state)])
    (append
      (list (%head s state "I-search"))
      (if (> matched 0) (list (cons #f (substring text 0 matched))) '())
      (if (< matched (string-length text))
          (list (cons fail (substring text matched (string-length text))))
          '())
      (cond
        [(%search-note s) => (lambda (note) (list (string-append " [" note "]")))]
        [error (list (string-append " [" error "]"))]
        [else '()]))))

(define (%bounds s)
  (views:bounds (%search-view s)))

;; A quit key stops a long find and then runs as the next key, so the
;; state the find was making fails and C-g goes back to the last state
;; that matched, as Emacs's isearch turns a quit in its search into C-g.
(define (%find s state position direction)
  (let-values ([(start end) (%bounds s)])
    (guard (c [(search:pattern-error? c) (values #f (search:pattern-error-description c (%state-text state)))]
              [(cancelled? c) (values #f #f)])
      (values (search:find (%buffer s) (%query-of s state) (max start (min end position)) direction start end start end) #f))))

;; Pending is never carried to a new state: it names only the state its
;; key made, as Emacs's isearch-adjusted lasts until the next key.
(define (%with state . fields)
  (let* ([get (lambda (key default) (let ([p (memq key fields)]) (if p (cadr p) default)))]
         [text (get 'text (%state-text state))] [style (get 'style (%state-style state))] [rule (get 'case (%state-case state))]
         [spaces (get 'spaces (%state-spaces state))] [folds? (get 'folds? (%state-folds? state))]
         [partial? (get 'partial? (%state-partial? state))])
    (make-%state text style rule spaces (%state-filter state) folds? partial?
                 (get 'direction (%state-direction state)) (get 'match (%state-match state))
                 (get 'success? (%state-success? state)) (get 'wrapped? (%state-wrapped? state))
                 (get 'overwrapped? (%state-overwrapped? state)) (get 'error (%state-error state))
                 (get 'matched-length (%state-matched-length state)) (get 'pending? #f)
                 (and (string=? text (%state-text state)) (eq? style (%state-style state)) (eq? rule (%state-case state))
                      (eq? spaces (%state-spaces state)) (eq? folds? (%state-folds? state)) (eq? partial? (%state-partial? state))
                      (%state-query state)))))

(define (%searched s state position)
  (let ([direction (%state-direction state)])
    (if (string=? (%state-text state) "")
        (%with state 'match #f 'success? #t 'error #f 'matched-length 0)
        (let-values ([(m error) (%find s state position direction)])
          (cond
            [m (%with state 'match m 'success? #t 'error #f 'matched-length (string-length (%state-text state))
                      'overwrapped? (and (%state-wrapped? state)
                                         (let ([o (search-origin s)])
                                           (if (eq? direction 'forward) (>= (search:match-start m) o) (<= (search:match-end m) o)))))]
            ;; As Emacs's isearch-search, a pattern that does not compile
            ;; runs no search, so it neither succeeds nor fails.
            [error (%with state 'error error 'matched-length (%fail-position s (%state-text state)))]
            [else (%with state 'success? #f 'error #f 'matched-length (%fail-position s (%state-text state)))])))))

;; A state whose pattern does not compile keeps the last match, and point
;; waits at its start, where the next search starts.
(define (%point-of state)
  (let ([m (%state-match state)])
    (cond
      [(not m) #f]
      [(or (%state-error state) (eq? (%state-direction state) 'backward)) (search:match-start m)]
      [else (search:match-end m)])))

(define (%push! s state)
  (%search-states-set! s (cons state (%search-states s)))
  (%after-change! s))

(define (%pop-failing! s)
  (let loop ()
    (when (and (pair? (cdr (%search-states s))) (or (not (%state-success? (%top s))) (%state-error (%top s))))
      (%search-states-set! s (cdr (%search-states s)))
      (loop))))

(define (%after-change! s)
  (let ([state (%top s)])
    (let ([p (%point-of state)])
      (when p (views:set-point! (%search-view s) p)))
    (fold-opener-show! (%search-folds s) (%state-match state))
    (%rescan! s)
    (updated s)))

(define (%end-highlights! s)
  (for-each search:end-highlight! (%search-highlights s))
  (%search-highlights-set! s '())
  (%cancel-timer! s))

(define (%cancel-timer! s)
  (when (%search-timer s) (timers:cancel! (%search-timer s)) (%search-timer-set! s #f)))

;; The first highlight, in the search's own view, always draws the current
;; match; isearch:lazy-highlight and its delay decide only where the
;; scan's other matches are drawn.
(define (%show-other-matches! s)
  (%search-timer-set! s #f)
  (let ([scan (%search-scan s)] [scope (lazy-highlight)] [own (car (%search-highlights s))])
    (when (and scan (not (eq? scope 'none)))
      (search:set-scan! own scan)
      (when (eq? scope 'all)
        (%search-highlights-set! s
          (cons own (map (lambda (v) (search:highlight! v (%search-client s) scan))
                         (remq (%search-view s) (views:showing (%buffer s))))))
        (%set-current! s)))))

(define (%hide-other-matches! s)
  (%cancel-timer! s)
  (let ([own (car (%search-highlights s))])
    (for-each search:end-highlight! (cdr (%search-highlights s)))
    (search:set-scan! own #f)
    (%search-highlights-set! s (list own))))

;; A failing state keeps the last match, which stays drawn, as Emacs keeps
;; the part of the text that matched highlighted.
;; A pattern that does not compile has no current match, as in Emacs,
;; though its state keeps the last one for the next search to start at.
(define (%current-match state) (and (not (%state-error state)) (%state-match state)))

(define (%set-current! s)
  (let ([m (%current-match (%top s))])
    (for-each (lambda (h) (search:set-current! h m faces:match)) (%search-highlights s))))

;; A scan stands while the new state's query has its matches, as after a
;; repeat, a wrap or a turn, so the count and the highlights stay.
(define (%rescan! s)
  (let* ([state (%top s)] [old (%search-scan s)] [text (%state-text state)]
         [bounds (call-with-values (lambda () (%bounds s)) cons)]
         [query (and (not (string=? text "")) (%query-of s state))])
    (unless (and old query (equal? bounds (%search-scan-bounds s)) (search:scan-answers? old query))
      (when old (search:stop-scan! old))
      (%hide-other-matches! s)
      (%search-scan-set! s #f)
      (when query
        (let ([m (%state-match state)])
          (guard (c [(search:pattern-error? c) (void)])
            (%search-scan-set! s
              (search:scan (%buffer s) query (car bounds) (cdr bounds)
                           (if m (search:match-start m) (search-origin s))
                           (lambda (scan)
                             (when (and (eq? scan (%search-scan s)) (search:scan-done? scan))
                               (updated s)))))
            (%search-scan-bounds-set! s bounds)))
        (if (or (>= (string-length text) (lazy-highlight-no-delay-length)) (zero? (lazy-highlight-delay)))
            (%show-other-matches! s)
            (%search-timer-set! s (call-as-owner %self (lambda () (timers:run-after (lazy-highlight-delay) (lambda () (%show-other-matches! s)))))))))
    (%set-current! s)))

(define (%keep found command)
  (or (eq? found keymap) (eq? found keys:universal-argument-keymap)))

(define (%push-keymap! s)
  (%search-end-keymap-set! s
    (keys:push-keymap! (%search-client s) keymap %keep (lambda () (%keymap-ended s)) (lambda () (prompt s)))))

(define (%keymap-ended s)
  (unless (or (%search-reading? s) (%search-ended? s))
    (%finish! s #f)))

(define (%clear-lingering! view)
  (let ([h (eq-hashtable-ref %lingering view #f)])
    (when h
      (search:end-highlight! h)
      (eq-hashtable-delete! %lingering view))))

(define (%finish! s cancelled?)
  (%search-ended?-set! s #t)
  (let* ([client (%search-client s)] [view (%search-view s)] [state (%top s)]
         [success (%last-success s)] [origin (search-origin s)])
    (when (eq? (eq-hashtable-ref %searches client #f) s)
      (eq-hashtable-delete! %searches client))
    (when (%search-end-keymap s) ((%search-end-keymap s)))
    (if cancelled?
        (begin
          (views:set-point! view origin)
          (fold-opener-show! (%search-folds s) #f))
        (begin
          (unless (string=? (%state-text state) "")
            (search:add-to-history! (%whole-query s state)))
          (fold-opener-finish! (%search-folds s) (and success (%state-match success)))
          (unless (= (views:point view) origin)
            (jump-history:push! (%buffer s) origin))))
    (%end-highlights! s)
    (let ([scan (%search-scan s)])
      (when scan
        (if (and (not cancelled?) (not (lazy-highlight-cleanup)) (%state-match state))
            (begin
              (%clear-lingering! view)
              (eq-hashtable-set! %lingering view (search:highlight! view #f scan)))
            (search:stop-scan! scan))))
    (ended s cancelled?)))

(define (%new view client query direction)
  (let* ([b (views:buffer view)] [point (views:point view)]
         [s (%new-search view client (buffers:anchor b point) (%folds-filter view (search:query-filter query))
                         (list (make-%state (search:query-text query) (search:query-style query) (search:query-case query)
                                            (search:query-spaces query) (search:query-filter query) (search-folds)
                                            (search:query-partial? query)
                                            direction #f #t #f #f #f 0 #f #f))
                         #f #f '() #f #f (make-fold-opener view) #f #f #f #f #f point #f)])
    (let ([old (current client)]) (when old (%finish! old #f)))
    (%clear-lingering! view)
    (%search-highlights-set! s (list (search:highlight! view client #f)))
    (eq-hashtable-set! %searches client s)
    (%push-keymap! s)
    s))

(define (start! view client query direction)
  (unless (views:view? view) (assertion-violation 'isearch:start! "not a view" view))
  (unless (search:query? query) (assertion-violation 'isearch:start! "not a query" query))
  (unless (memq direction '(forward backward)) (assertion-violation 'isearch:start! "not a direction" direction))
  (let ([s (%new view client query direction)])
    (unless (string=? (search:query-text query) "")
      (let ([state (%searched s (%top s) (views:point view))])
        (%search-states-set! s (list state))))
    (%after-change! s)
    (started s)
    s))

(define (%start style direction)
  (let ([s (%new (views:current) (web:current-client) (search:make-query "" style) direction)])
    (%after-change! s)
    (started s)
    s))

(define (end! s)
  (%check 'isearch:end! s)
  (unless (%search-ended? s)
    (%finish! s #f)))

(define (%current who)
  (or (current (web:current-client))
      (assertion-violation who "no search runs for this client")))

(commands:define-command (forward [regexp? (commands:prefix-argument)])
  "Starts a search forward in isearch:default-style; with a prefix argument, a regexp search."
  (%start (if regexp? search:regexp (default-style)) (search:direction forward)))

(commands:define-command (backward [regexp? (commands:prefix-argument)])
  "Starts a search backward, as isearch:forward."
  (%start (if regexp? search:regexp (default-style)) (search:direction backward)))

(commands:define-command (forward-regexp [literal? (commands:prefix-argument)])
  "Starts a regexp search forward; with a prefix argument, a literal one."
  (%start (if literal? search:literal search:regexp) (search:direction forward)))

(commands:define-command (backward-regexp [literal? (commands:prefix-argument)])
  "Starts a regexp search backward; with a prefix argument, a literal one."
  (%start (if literal? search:literal search:regexp) (search:direction backward)))

(commands:define-command (forward-word [literal? (commands:prefix-argument)])
  "Starts a search forward in search:word; with a prefix argument, a literal one."
  (%start (if literal? search:literal search:word) (search:direction forward)))

(commands:define-command (forward-symbol)
  "Starts a search forward in search:symbol."
  (%start search:symbol (search:direction forward)))

(define (%symbol-at view)
  (let-values ([(a z) (syntax:symbol-bounds (views:buffer view) (views:point view))])
    (and a (< a z) (cons a z))))

;; The symbol's text is added as a yank, as Emacs's
;; isearch-forward-symbol-at-point adds it, so a capital in it does not
;; make the search exact.
(commands:define-command (forward-symbol-at-point [n (and (commands:prefix-argument) (commands:prefix-number))])
  "Starts a symbol search forward for the symbol at point, from its start; with a count n, goes n matches on, backward for a negative n."
  (let* ([view (views:current)] [bounds (%symbol-at view)] [s (%start search:symbol (search:direction forward))])
    (cond
      [bounds
       (views:set-point! view (car bounds))
       (%yank! s (buffers:text-between (buffers:document (views:buffer view)) (car bounds) (cdr bounds)))
       (when n (%repeat-toward! s (search:direction forward) n #t))]
      [else (%push! s (%with (%top s) 'error "No symbol at point"))])))

(commands:define-command (forward-thing-at-point)
  "Starts a search forward for the active region's text, deactivating the region, or else the symbol at point."
  (let* ([view (views:current)] [mark (views:mark view)] [point (views:point view)]
         [s (%start search:literal (search:direction forward))]
         [bounds (if (and mark (not (= mark point)))
                     (begin (views:set-mark! view #f) (cons (min mark point) (max mark point)))
                     (%symbol-at view))])
    (cond
      [bounds
       (views:set-point! view (car bounds))
       (%yank! s (buffers:text-between (buffers:document (views:buffer view)) (car bounds) (cdr bounds)))]
      [else (%push! s (%with (%top s) 'error "No thing at point"))])))

;; Every text a search takes from elsewhere is added as Emacs's
;; isearch-yank-string adds it: downcased while the search folds case, so
;; it adds no capital that would make the search exact, and quoted in a
;; regexp search, since it is text to find.
(define (%yank! s text)
  (let* ([state (%top s)] [text (if (%folds-case? s state) (string-downcase text) text)])
    (%add! s (if (eq? (%state-style state) search:regexp) (search:regexp-quote text) text) #t #f)))

;; Adding to a failing search searches again only for a regexp, which
;; added characters can make match; a longer literal, word or symbol text
;; cannot. In a backward search the match keeps its start when it can,
;; though only a yank may then end past the origin, as in Emacs.
;; FALLBACK, a position or #f, is where the search goes back to for a
;; character that loosens a regexp.
(define (%add! s added yank? fallback)
  (let* ([state (%top s)] [text (string-append (%state-text state) added)]
         [new (%with state 'text text 'partial? #t)])
    (%search-yanked?-set! s #f)
    (if (and (not (%state-success? state)) (not (string=? (%state-text state) "")) (not (eq? (%state-style state) search:regexp)))
        (%push! s (%with new 'error #f 'matched-length (%fail-position s text)))
        (let* ([m (%state-match state)]
               [origin (search-origin s)]
               [position (if m (search:match-start m) (views:point (%search-view s)))]
               [stay (and m (not fallback) (eq? (%state-direction state) 'backward)
                          (let-values ([(here error) (%find s new (search:match-start m) (search:direction forward))])
                            (and here (= (search:match-start here) (search:match-start m)) (or yank? (<= (search:match-end here) origin))
                                 here)))])
          (%push! s (cond
                      [stay (%with new 'match stay 'success? #t 'error #f 'matched-length (string-length text))]
                      [fallback (%with (%searched s new fallback) 'pending? #t)]
                      [else (%searched s new (if (eq? (%state-direction state) 'backward)
                                                 (if m (min origin (search:match-end m)) position)
                                                 position))]))))))

(define (%escaped-at-end? text)
  (let loop ([i (string-length text)] [odd? #f])
    (if (and (> i 0) (char=? (string-ref text (- i 1)) #\\))
        (loop (- i 1) (not odd?))
        odd?)))

(define (%other-end s state)
  (let ([m (%state-match state)])
    (cond
      [(not m) (%search-barrier s)]
      [(eq? (%state-direction state) 'forward) (search:match-start m)]
      [else (search:match-end m)])))

;; As Emacs's isearch-fallback, in PCRE2's syntax: an unescaped * or ?
;; goes back past the states that end in a postfix operator or hold an
;; error, to the match before the last term, so the looser pattern can
;; match before the current match; a } that closes a {...} also goes back
;; past the states typed inside the braces, which PCRE2 reads as text
;; where Emacs's \{ is an error; | goes back to where the last search key
;; started, its barrier. Nothing goes back after two states with errors,
;; but for }.
(define (%fallback-position s c)
  (let* ([states (%search-states s)] [state (car states)] [text (%state-text state)])
    (define (postfix-end? frame)
      (let* ([t (%state-text frame)] [n (string-length t)])
        (and (> n 0) (memv (string-ref t (- n 1)) '(#\* #\? #\+ #\})) (not (%escaped-at-end? (substring t 0 (- n 1)))))))
    (define (opening-brace)
      (let loop ([i (- (string-length text) 1)])
        (cond
          [(< i 0) #f]
          [(and (char=? (string-ref text i) #\{) (not (%escaped-at-end? (substring text 0 i)))) i]
          [else (loop (- i 1))])))
    (define (back-to position)
      (let ([barrier (%search-barrier s)])
        (if (eq? (%state-direction state) 'forward) (max position barrier) (min position barrier))))
    (and (eq? (%state-style state) search:regexp)
         (memv c '(#\* #\? #\} #\|))
         (not (%escaped-at-end? text))
         (or (char=? c #\}) (not (%state-error state)) (null? (cdr states)) (not (%state-error (cadr states))))
         (cond
           [(char=? c #\|) (%search-barrier s)]
           [(and (char=? c #\}) (not (opening-brace))) #f]
           [else
            (let* ([inside (if (char=? c #\}) (opening-brace) (string-length text))]
                   [stack (let skip ([stack states])
                            (if (and (pair? (cdr stack)) (> (string-length (%state-text (car stack))) inside)) (skip (cdr stack)) stack))])
              (let loop ([stack stack])
                (if (and (pair? (cdr stack)) (or (%state-error (car stack)) (postfix-end? (car stack))))
                    (loop (cdr stack))
                    (back-to (if (pair? (cdr stack)) (%other-end s (cadr stack)) (%search-barrier s))))))]))))

(define (%add-char! s c n)
  (%add! s (make-string (max n 0) c) #f (%fallback-position s c)))

(commands:define-command (printing-char [n (commands:prefix-number)])
  "Adds the typed character, n times, and searches again."
  (let ([c (keys:typed-char)])
    (unless c (assertion-violation 'isearch:printing-char "no character was typed"))
    (%add-char! (%current 'isearch:printing-char) c n)))

(commands:define-command (quote-char [n (commands:prefix-number)])
  "Reads a key and adds its character, n times."
  (let* ([s (%current 'isearch:quote-char)] [c (keys:key-char (keys:read-key))])
    (unless c (error 'isearch:quote-char "not a character"))
    (%add-char! s c n)))

(commands:define-command (delete-char)
  "Goes back to the state before the last key that changed the search."
  (let ([s (%current 'isearch:delete-char)])
    (when (pair? (cdr (%search-states s)))
      (%search-states-set! s (cdr (%search-states s)))
      (unless (%state-match (%top s))
        (views:set-point! (%search-view s) (search-origin s)))
      (%after-change! s))))

(commands:define-command (del-char [n (commands:prefix-number)])
  "Deletes n characters from the end of the text and searches again from the current match."
  (let* ([s (%current 'isearch:del-char)] [state (%top s)] [text (%state-text state)]
         [kept (substring text 0 (max 0 (- (string-length text) n)))] [m (%state-match state)])
    (%push! s (%searched s (%with state 'text kept 'partial? #t) (if m (search:match-start m) (search-origin s))))))

;; A repeat starts at point, which is where | goes back to, as Emacs's
;; isearch-repeat sets isearch-barrier.
(define (%repeat! s direction n)
  (%search-barrier-set! s (views:point (%search-view s)))
  (let loop ([n n])
    (when (> n 0)
      (let* ([state (%top s)] [turned? (not (eq? direction (%state-direction state)))]
             [text (if (string=? (%state-text state) "")
                       (let ([h (if (eq? (%state-style state) search:regexp) (search:regexp-history) (search:history))])
                         (if (null? h) "" (car h)))
                       (%state-text state))]
             [state (%with state 'text text 'direction direction 'partial? #f)]
             [m (%state-match state)])
        (cond
          [(string=? text "")
           (unless turned? (%push! s (%with state 'error "No previous search string")))]
          [(and turned? m (not (repeat-on-direction-change)))
           (%push! s (%with state 'success? #t 'error #f))
           (loop (- n 1))]
          [(and (not (%state-success? state)) (not (eq? (wrap) 'never)) (%state-error state)) (loop (- n 1))]
          [(and (not (%state-success? state)) (eq? (wrap) 'pause))
           (%push! s (%wrapped s state direction))
           (loop (- n 1))]
          [else
           (let ([next (%searched s state (cond
                                            [(not m) (views:point (%search-view s))]
                                            [(eq? direction 'forward)
                                             (if (= (search:match-start m) (search:match-end m)) (+ (search:match-end m) 1) (search:match-end m))]
                                            [else (if (= (search:match-start m) (search:match-end m)) (- (search:match-start m) 1) (search:match-start m))]))])
             (%push! s (if (and (not (%state-success? next)) (eq? (wrap) 'immediately))
                           (%wrapped s state direction)
                           next)))
           (loop (- n 1))])))))

(define (%turn! s direction)
  (let ([state (%top s)])
    (unless (or (eq? direction (%state-direction state)) (not (%state-match state)))
      (%push! s (%with state 'direction direction)))))

(define (%opposite direction)
  (if (eq? direction 'forward) (search:direction backward) (search:direction forward)))

;; As Emacs's isearch-repeat-forward, turning around takes one step of the
;; repeat, which a count given adds, so C-u 2 C-r in a forward search goes
;; back two; a negative count goes back that many matches and then turns
;; again on the match reached.
(define (%repeat-toward! s direction n counted?)
  (cond
    [(< n 0)
     (%repeat-toward! s (%opposite direction) (- n) #t)
     (%turn! s direction)]
    [(and counted? (not (repeat-on-direction-change)) (not (eq? direction (%state-direction (%top s)))))
     (%repeat! s direction (+ n 1))]
    [else (%repeat! s direction n)]))

(define (%wrapped s state direction)
  (let-values ([(start end) (%bounds s)])
    (%searched s (%with state 'wrapped? #t) (if (eq? direction 'forward) start end))))

(commands:define-command (repeat-forward [n (commands:prefix-number)])
  "Goes to the nth next match, turning the search forward; for a negative n, goes back that many and turns forward there."
  (%repeat-toward! (%current 'isearch:repeat-forward) (search:direction forward) n (and (commands:prefix-argument) #t)))

(commands:define-command (repeat-backward [n (commands:prefix-number)])
  "As isearch:repeat-forward, backward."
  (%repeat-toward! (%current 'isearch:repeat-backward) (search:direction backward) n (and (commands:prefix-argument) #t)))

(define (%from-end! s from-start? n)
  (let-values ([(start end) (%bounds s)])
    (let* ([direction (%state-direction (%top s))]
           [state (%with (%top s) 'direction (if from-start? (search:direction forward) (search:direction backward)) 'wrapped? #f 'partial? #f)])
      (let loop ([k n] [position (if from-start? start end)] [last #f])
        (if (= k 0)
            (%push! s last)
            (let ([next (%searched s state position)])
              (if (and (%state-success? next) (%state-match next))
                  (let ([m (%state-match next)])
                    (loop (- k 1) (if from-start? (search:match-end m) (search:match-start m)) next))
                  (%push! s next)))))
      (%turn! s direction))))

(commands:define-command (beginning-of-buffer [n (commands:prefix-number)])
  "Goes to the nth match from the start of the view's bounds."
  (%from-end! (%current 'isearch:beginning-of-buffer) #t (max n 1)))

(commands:define-command (end-of-buffer [n (commands:prefix-number)])
  "Goes to the nth match from the end."
  (%from-end! (%current 'isearch:end-of-buffer) #f (max n 1)))

(commands:define-command (cancel)
  "Ends the search, puts point back where it started, and raises &cancelled."
  (let ([s (%current 'isearch:cancel)])
    (%finish! s #t)
    (raise (%quit))))

(define (%quit) (make-cancelled #f))

(commands:define-command (abort)
  "In a failing search, or one whose pattern is unfinished, goes back to the last state that matched; otherwise cancels."
  (let* ([s (%current 'isearch:abort)] [state (%top s)])
    (if (or (not (%state-success? state)) (%state-error state))
        (begin (%pop-failing! s) (%after-change! s))
        (cancel))))

(commands:define-command (exit)
  "Ends the search at the current match; with no text typed, reads one and searches once."
  (let ([s (%current 'isearch:exit)])
    (if (string=? (%state-text (%top s)) "")
        (begin (%edit! s "search" #f) (let ([s (current (web:current-client))]) (when s (%finish! s #f))))
        (%finish! s #f))))

;; While the search fails its match stays, so each yank goes on from
;; where the last one ended, as Emacs's isearch-yank-internal does.
(define (%yank-start s)
  (let ([state (%top s)])
    (or (and (not (%state-success? state)) (%search-yank-end s))
        (let ([m (%state-match state)])
          (if m (search:match-end m) (views:point (%search-view s)))))))

(define (%yank-to! s from to)
  (%search-yank-end-set! s (and (not (%state-success? (%top s))) to))
  (when (> to from)
    (%yank! s (buffers:text-between (buffers:document (%buffer s)) from to))))

(define (%class-at? s p classes)
  (and (<= p (document:length (buffers:document (%buffer s))))
       (memq (syntax:character-class-after (%buffer s) p) classes)))

;; As Emacs's isearch--yank-char-or-syntax, a word or symbol is taken when
;; it starts at the next character or the one after it, so C-w after foo
;; in foo-bar takes -bar.
(define (%char-or-syntax-end s from n classes past)
  (let loop ([k (max n 1)] [p from])
    (cond
      [(= k 0) p]
      [(or (%class-at? s p classes) (%class-at? s (+ p 1) classes)) (loop (- k 1) (past p))]
      [else (loop (- k 1) (%char-end s p))])))

(commands:define-command (yank-word-or-char [n (commands:prefix-number)])
  "Adds the next n words after the match, each a word when one starts at the next character or the one after it, else a character."
  (let* ([s (%current 'isearch:yank-word-or-char)] [from (%yank-start s)])
    (%yank-to! s from (%char-or-syntax-end s from n (list (syntax:character-class word))
                                           (lambda (p) (editing:forward-word-position (%buffer s) p 1))))))

(define (%char-end s from)
  (min (+ from 1) (document:length (buffers:document (%buffer s)))))

(commands:define-command (yank-symbol-or-char [n (commands:prefix-number)])
  "As isearch:yank-word-or-char, with symbols."
  (let* ([s (%current 'isearch:yank-symbol-or-char)] [from (%yank-start s)])
    (%yank-to! s from (%char-or-syntax-end s from n (list (syntax:character-class word) (syntax:character-class symbol))
                                           (lambda (p) (%symbols-end (%buffer s) p 1))))))

(define (%symbols-end b from n)
  (let ([len (document:length (buffers:document b))])
    (let loop ([k n] [p from])
      (if (= k 0)
          p
          (let-values ([(a z) (syntax:symbol-bounds b p)])
            (cond
              [(and a (> z p)) (loop (- k 1) z)]
              [(< p len) (loop k (+ p 1))]
              [else p]))))))

(commands:define-command (yank-char [n (commands:prefix-number)])
  "Adds the next n characters after the match."
  (let* ([s (%current 'isearch:yank-char)] [from (%yank-start s)])
    (%yank-to! s from (min (+ from (max n 1)) (document:length (buffers:document (%buffer s)))))))

;; As Emacs's search-forward under the buffer's case-fold-search, the
;; character is found by search:case-fold, not by the search's own rule.
(define (%nth-char-position s from char n)
  (let* ([doc (buffers:document (%buffer s))] [len (document:length doc)]
         [same? (if (eq? (search:case-fold) (search:case exact)) char=? char-ci=?)])
    (let loop ([p from] [k n])
      (cond
        [(>= p len) #f]
        [(let ([t (document:token doc p)]) (and (char? t) (same? t char))) (if (= k 1) p (loop (+ p 1) (- k 1)))]
        [else (loop (+ p 1) k)]))))

(commands:define-command (yank-until-char [char (keys:key-char (keys:read-key "Yank until character: "))] [n (commands:prefix-number)])
  "Reads a character and adds the text after the match up to the nth following one, without it."
  (unless char (error 'isearch:yank-until-char "not a character"))
  (let* ([s (%current 'isearch:yank-until-char)] [from (%yank-start s)] [to (%nth-char-position s from char (max n 1))])
    (if to
        (%yank-to! s from to)
        (%note! s (format "`~a' not found" char) 2))))

(commands:define-command (yank-line [n (commands:prefix-number)])
  "Adds the rest of the line after the match, and n - 1 lines more; at a line's end, the next n lines."
  (let* ([s (%current 'isearch:yank-line)] [doc (buffers:document (%buffer s))] [from (%yank-start s)]
         [last (document:line doc (- (document:length doc) 1))]
         [line-end? (or (>= from (- (document:length doc) 1)) (eqv? (document:token doc from) #\newline))]
         [line (+ (document:line doc from) (max n 1) (if line-end? 0 -1))]
         [to (if (< line last) (- (document:line-start doc (+ line 1)) 1) (- (document:length doc) 1))])
    (%yank-to! s from (max to from))))

(commands:define-command (yank-kill)
  "Adds the newest kill's text."
  (let ([s (%current 'isearch:yank-kill)] [kill (kill-ring:current)])
    (unless kill (error 'isearch:yank-kill "Kill ring is empty"))
    (%yank! s (kill-ring:text kill))
    (%search-yanked?-set! s #t)))

(commands:define-command (yank-pop [n (commands:prefix-number)])
  "Replaces the text the last yank added with the nth older kill."
  (let ([s (%current 'isearch:yank-pop)])
    (if (not (%search-yanked? s))
        (yank-kill)
        (let ([kill (kill-ring:rotate! n)])
          (%search-states-set! s (cdr (%search-states s)))
          (%yank! s (kill-ring:text kill))
          (%search-yanked?-set! s #t)))))

(commands:define-command (paste text)
  "Adds pasted TEXT as a yank, for editing:paste, which the search's keymap remaps here."
  (unless (string? text) (assertion-violation 'isearch:paste "not a string" text))
  (%yank! (%current 'isearch:paste) text))

(define (%ring s)
  (if (eq? (%state-style (%top s)) search:regexp) (search:regexp-history) (search:history)))

;; M-p opens M-e's prompt rather than searching, as Emacs does under
;; search-ring-update's default, so a past text can be mended first.
(define (%ring-edit! s step)
  (let ([ring (%ring s)])
    (if (null? ring)
        (%edit! s "I-search" #f)
        (let ([i (mod (+ (or (%search-ring-index s) (if (< step 0) 0 -1)) step) (length ring))])
          (%search-ring-index-set! s i)
          (%edit! s "I-search" (+ i 1))))))

(commands:define-command (ring-retreat)
  "Reads the text in the minibuffer, as isearch:edit-string, starting with the previous one of the search's history, round from the oldest to the newest."
  (%ring-edit! (%current 'isearch:ring-retreat) 1))

(commands:define-command (ring-advance)
  "As isearch:ring-retreat, toward newer texts."
  (%ring-edit! (%current 'isearch:ring-advance) -1))

(define (%edit-exit direction)
  (lambda ()
    (let ([p (minibuffer:current-prompt)])
      (minibuffer:exit! p (cons direction (minibuffer:input p))))))

(commands:define-command (edit-forward)
  "Ends isearch:edit-string's read and searches forward."
  ((%edit-exit (search:direction forward))))

(commands:define-command (edit-backward)
  "Ends isearch:edit-string's read and searches backward."
  ((%edit-exit (search:direction backward))))

;; The search's keymap is off while THUNK reads, since it binds the
;; printing characters, which must edit the prompt.
(define (call-suspended s thunk)
  (%check 'isearch:call-suspended s)
  (unless (procedure? thunk) (assertion-violation 'isearch:call-suspended "not a procedure" thunk))
  (%search-reading?-set! s #t)
  ((%search-end-keymap s))
  (let ([v (guard (c [(or (serious-condition? c) (cancelled? c)) (%search-reading?-set! s #f) (%push-keymap! s) (raise c)])
             (thunk))])
    (%search-reading?-set! s #f)
    (%push-keymap! s)
    v))

;; As Emacs's minibuffer-lazy-highlight-setup, the highlight follows the
;; search's own lazy-highlight options, and the total shows before the
;; question only once the scan has counted every match. A stop passes
;; every handler, so a winder ends the highlight; it also runs at each
;; pause of the task, which ends nothing.
(define (call-with-input-highlight view client start end query-of thunk)
  (define who 'isearch:call-with-input-highlight)
  (unless (views:view? view) (assertion-violation who "not a view" view))
  (unless (and (fixnum? start) (fixnum? end) (fx<= 0 start end)) (assertion-violation who "not a range" start end))
  (unless (procedure? query-of) (assertion-violation who "not a procedure" query-of))
  (unless (procedure? thunk) (assertion-violation who "not a procedure" thunk))
  (let ([b (views:buffer view)] [shown #f] [timer #f] [prompt #f] [question #f] [task (current-task)])
    (define (count! scan)
      (when (and prompt (lazy-count) shown (eq? scan (car shown)) (search:scan-done? scan))
        (minibuffer:set-question! prompt (format "~a ~a" (search:scan-count scan) question))))
    (define (scan! input)
      (set! timer #f)
      (guard (c [(search:pattern-error? c) (void)])
        (let ([scan (search:scan b (query-of input) start end (max start (min end (views:point view))) count!)])
          (set! shown (cons scan (search:highlight! view client scan))))))
    (define (unshow!)
      (when timer (timers:cancel! timer) (set! timer #f))
      (when shown
        (search:end-highlight! (cdr shown))
        (search:stop-scan! (car shown))
        (set! shown #f)))
    (define (show! input)
      (unshow!)
      (when (and prompt (lazy-count)) (minibuffer:set-question! prompt question))
      (unless (or (string=? input "") (eq? (lazy-highlight) 'none))
        (if (or (>= (string-length input) (lazy-highlight-no-delay-length)) (zero? (lazy-highlight-delay)))
            (scan! input)
            (set! timer (call-as-owner %self (lambda () (timers:run-after (lazy-highlight-delay) (lambda () (scan! input)))))))))
    (define (follow p) (when (eq? p prompt) (show! (minibuffer:input p))))
    (define (end!)
      (set! prompt #f)
      (if (or (lazy-highlight-cleanup) (not shown))
          (unshow!)
          (begin
            (search:end-highlight! (cdr shown))
            (%clear-lingering! view)
            (eq-hashtable-set! %lingering view (search:highlight! view #f (car shown)))
            (set! shown #f))))
    (hooks:add! minibuffer:input-changed follow)
    (dynamic-wind
      void
      (lambda ()
        (minibuffer:call-with-setup
          (lambda (p)
            (set! prompt p)
            (set! question (minibuffer:prompt-question p))
            (show! (minibuffer:input p)))
          thunk))
      (lambda ()
        (unless (memq (task-state task) '(paused woken))
          (hooks:remove! minibuffer:input-changed follow)
          (end!))))))

;; As Emacs's isearch-edit-string, the cursor starts on the failing part,
;; the part to mend.
(define (%edit! s word recalled)
  (let* ([state (%top s)] [text (%state-text state)] [regexp? (eq? (%state-style state) search:regexp)])
    (let ([answer (guard (c [(cancelled? c) (abort) (raise c)])
                    (call-suspended s
                      (lambda ()
                        (let-values ([(start end) (%bounds s)])
                          (call-with-input-highlight (%search-view s) (%search-client s) start end
                            (lambda (input) (%whole-query s (%with state 'text input 'partial? #f)))
                            (lambda ()
                              (minibuffer:call-with-setup
                                (lambda (p)
                                  (if recalled
                                      (minibuffer:recall! p recalled)
                                      (let ([v (minibuffer:prompt-view p)])
                                        (minibuffer:set-input! p text)
                                        (when v
                                          (views:set-point! v (+ (minibuffer:input-start p) (min (%state-matched-length state) (string-length text)))))))
                                  (minibuffer:add-keymap! p edit-keymap))
                                (lambda ()
                                  (minibuffer:read (%head s state word) (if regexp? search:regexp-history search:history))))))))))])
      (let* ([typed (if (pair? answer) (cdr answer) answer)]
             [text (if (string=? typed "") (let ([ring (%ring s)]) (if (null? ring) "" (car ring))) typed)]
             [direction (if (pair? answer) (car answer) (%state-direction state))]
             [m (%state-match state)])
        (%push! s (%searched s (%with state 'text text 'direction direction 'wrapped? #f 'partial? #f)
                             (if m (search:match-start m) (search-origin s))))))))

(commands:define-command (edit-string)
  "Reads the text in the minibuffer, starting with the current text, then searches with what was read, or with the newest past search for an empty answer."
  (%edit! (%current 'isearch:edit-string) "I-search" #f))

(define (%toggled! s . fields)
  (let* ([state (apply %with (%top s) 'partial? #f fields)] [m (%state-match state)])
    (%push! s (%searched s state (if m (search:match-start m) (search-origin s))))))

(define (%note! s text seconds)
  (%search-note-set! s text)
  (call-as-owner %self (lambda () (timers:run-after seconds (lambda () (%search-note-set! s #f))))))

(commands:define-command (toggle-case-fold)
  "Switches the search between the fold and exact case rules."
  (let* ([s (%current 'isearch:toggle-case-fold)] [exact? (not (%folds-case? s (%top s)))])
    (%toggled! s 'case (if exact? (search:case fold) (search:case exact)))
    (%note! s (if exact? "case insensitive" "case sensitive") 1)))

(define (%toggle-style! who style)
  (let ([s (%current who)])
    (%toggled! s 'style (if (eq? (%state-style (%top s)) style) search:literal style))))

(commands:define-command (toggle-regexp)
  "Switches between search:regexp and search:literal."
  (%toggle-style! 'isearch:toggle-regexp search:regexp))

(commands:define-command (toggle-word)
  "Switches between search:word and search:literal."
  (%toggle-style! 'isearch:toggle-word search:word))

(commands:define-command (toggle-symbol)
  "Switches between search:symbol and search:literal."
  (%toggle-style! 'isearch:toggle-symbol search:symbol))

(commands:define-command (toggle-lax-whitespace)
  "Switches the search's whitespace rule between lax and literal."
  (let* ([s (%current 'isearch:toggle-lax-whitespace)] [lax? (not (eq? (%state-spaces (%top s)) (search:spaces lax)))])
    (%toggled! s 'spaces (if lax? (search:spaces lax) (search:spaces literal)))
    (%note! s (if lax? "match spaces loosely" "match spaces literally") 1)))

(commands:define-command (toggle-search-folds)
  "Switches whether this search finds matches in folds."
  (let* ([s (%current 'isearch:toggle-search-folds)] [folds? (not (%state-folds? (%top s)))])
    (%toggled! s 'folds? folds?)
    (%note! s (if folds? "match also invisible text" "match only visible text") 1)))

(commands:define-command (clear-highlights [view (views:current)])
  "Removes the highlights that ended searches left in VIEW."
  (%clear-lingering! view))

(define (%end-all!)
  (vector-for-each (lambda (s) (%finish! s #t)) (hashtable-values %searches))
  (vector-for-each search:end-highlight! (hashtable-values %lingering)))

(keys:bind! keys:global "C-s" forward)
(keys:bind! keys:global "C-r" backward)
(keys:bind! keys:global "C-M-s" forward-regexp)
(keys:bind! keys:global "C-M-r" backward-regexp)
(keys:bind! keys:global "M-s w" forward-word)
(keys:bind! keys:global "M-s _" forward-symbol)
(keys:bind! keys:global "M-s ." forward-symbol-at-point)
(keys:bind! keys:global "M-s M-." forward-thing-at-point)
(for-each (lambda (key) (keys:bind! keymap key printing-char)) '("<printing-char>" "SPC" "TAB" "C-j" "S-SPC"))
(keys:bind! keymap "C-q" quote-char)
(keys:bind! keymap "DEL" delete-char)
(keys:bind! keymap "C-M-d" del-char)
(keys:bind! keymap "C-s" repeat-forward)
(keys:bind! keymap "C-M-s" repeat-forward)
(keys:bind! keymap "C-r" repeat-backward)
(keys:bind! keymap "C-M-r" repeat-backward)
(keys:bind! keymap "M-s M-<" beginning-of-buffer)
(keys:bind! keymap "M-s M->" end-of-buffer)
(keys:bind! keymap "C-g" abort)
(keys:bind! keymap "ESC" cancel)
(keys:bind! keymap "RET" exit)
(keys:bind! keymap "C-w" yank-word-or-char)
(keys:bind! keymap "C-M-w" yank-symbol-or-char)
(keys:bind! keymap "C-M-y" yank-char)
(keys:bind! keymap "C-M-z" yank-until-char)
(keys:bind! keymap "M-s C-e" yank-line)
(keys:bind! keymap "C-y" yank-kill)
(keys:bind! keymap "M-y" yank-pop)
(keys:remap! keymap editing:paste paste)
(keys:bind! keymap "M-p" ring-retreat)
(keys:bind! keymap "M-n" ring-advance)
(keys:bind! keymap "M-e" edit-string)
(keys:bind! keymap "M-s e" edit-string)
(keys:bind! keymap "M-s c" toggle-case-fold)
(keys:bind! keymap "M-c" toggle-case-fold)
(keys:bind! keymap "M-s r" toggle-regexp)
(keys:bind! keymap "M-r" toggle-regexp)
(keys:bind! keymap "M-s w" toggle-word)
(keys:bind! keymap "M-s _" toggle-symbol)
(keys:bind! keymap "M-s SPC" toggle-lax-whitespace)
(keys:bind! keymap "M-s i" toggle-search-folds)
;; Bound here as well as globally, the prefix-argument keys keep the
;; search, so a count can come before one of its keys.
(keys:bind! keymap "C-u" keys:universal-argument)
(keys:bind! keymap "M--" keys:negative-argument)
(for-each (lambda (d) (keys:bind! keymap (string-append "M-" (number->string d)) keys:digit-argument)) (iota 10))
(keys:bind! edit-keymap "C-s" edit-forward)
(keys:bind! edit-keymap "C-r" edit-backward)
(tables:set! web:stylesheets 'isearch "isearch/isearch.css")
(on-unload %end-all!)

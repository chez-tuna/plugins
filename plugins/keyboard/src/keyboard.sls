#!tuna
(import (buffers) (views) (keys) (commands) (layout) (web) (haml) (minibuffer) (isearch) (editing)
        (hooks) (options) (tables) (timers))

(define %self (current-owner))

(define-record-type (%key %make-key %key?)
  (sealed #t)
  (fields kind value label aria-label shifted width repeats?))

(define-record-type (%layout %make-layout %layout?)
  (sealed #t)
  (fields name layers))

(define-record-type (%row %make-row %row?)
  (sealed #t)
  (fields name keys show))

(define-record-type (%place %make-place %place?)
  (sealed #t)
  (fields side n))

(options:define-option layout #f (lambda (v) (or (not v) (%layout? v)))
  "The layout of the keyboard's main block, read in the selected view's buffer; #f for none.")

(options:define-option long-press-delay 0.6 (lambda (v) (and (real? v) (finite? v) (positive? v)))
  "Seconds a finger holds a modifier to lock it, and a repeating key before it repeats.")

(options:define-option repeat-interval 0.065 (lambda (v) (and (real? v) (finite? v) (positive? v)))
  "Seconds between the repeats of a held repeating key.")

(options:define-option haptics? #f boolean?
  "Whether a touch on a key makes the device tick, where the browser lets a page do so.")

(tables:define-table rows
  "Where rows outside the layout show: each row's place, from keyboard:above or keyboard:below.")

(tables:define-table tap-commands
  "Commands that, run by a tap, show the keyboard when the view tapped asks for it through keys:on-screen-keyboard.")

(tables:define-table key-looks
  "Maps a name to a procedure of a client and a key that returns a look, a symbol drawn as the key's data-keyboard-look, or #f.")

(define %modifiers '(control meta super shift))

(define (%one-key? v)
  (and (string? v) (fx> (string-length v) 0) (fx= 1 (length (keys:sequence-keys v)))))

(define (%single-letter? s)
  (and (fx= (string-length s) 1) (char-lower-case? (string-ref s 0)) (char-upper-case? (char-upcase (string-ref s 0)))))

(define (%make-key! who kind value label aria-label shifted width repeats?)
  (case kind
    [(name) (unless (%one-key? value) (assertion-violation who "not one key's name" value))]
    [(modifier) (unless (memq value %modifiers) (assertion-violation who "not a modifier" value))]
    [(layer) (unless (symbol? value) (assertion-violation who "not a layer's name" value))])
  (unless (or (not label) (string? label) (html? label))
    (assertion-violation who "not a string or HTML" label))
  (unless (or (not aria-label) (string? aria-label))
    (assertion-violation who "not a string" aria-label))
  (unless (or (not shifted) (%one-key? shifted))
    (assertion-violation who "not one key's name" shifted))
  (unless (and (real? width) (exact? width) (positive? width))
    (assertion-violation who "not a positive exact width" width))
  (%make-key kind value label aria-label
             (or shifted (and (eq? kind 'name) (%single-letter? value) (string (char-upcase (string-ref value 0)))))
             width (and repeats? #t)))

(define-syntax key
  (lambda (x)
    (define (invalid c) (syntax-violation 'keyboard:key "invalid clause" x c))
    (define (named? s name) (and (identifier? s) (eq? (syntax->datum s) name)))
    (define (what-parts w)
      (syntax-case w ()
        [(m id) (and (named? #'m 'modifier) (identifier? #'id)) (list #''modifier #''id)]
        [(l id) (and (named? #'l 'layer) (identifier? #'id)) (list #''layer #''id)]
        [id (named? #'id 'hide) (list #''hide #'#f)]
        [id (named? #'id 'gap) (list #''gap #'#f)]
        [e (list #''name #'e)]))
    (syntax-case x ()
      [(_ what clause ...)
       (let loop ([clauses #'(clause ...)] [seen '()] [label #'#f] [aria #'#f] [shifted #'#f] [width #'1] [repeats #'#f])
         (if (null? clauses)
             (with-syntax ([(kind value) (what-parts #'what)] [label label] [aria aria] [shifted shifted]
                           [width width] [repeats repeats])
               #'(%make-key! 'keyboard:key kind value label aria shifted width repeats))
             (let* ([c (car clauses)]
                    [name (syntax-case c () [(k . _) (identifier? #'k) (syntax->datum #'k)] [_ (invalid c)])])
               (when (memq name seen)
                 (syntax-violation 'keyboard:key "clause given twice" x c))
               (let ([seen (cons name seen)] [rest (cdr clauses)])
                 (define (expression) (syntax-case c () [(_ e) #'e] [_ (invalid c)]))
                 (case name
                   [(label) (loop rest seen (expression) aria shifted width repeats)]
                   [(aria-label) (loop rest seen label (expression) shifted width repeats)]
                   [(shifted) (loop rest seen label aria (expression) width repeats)]
                   [(width) (loop rest seen label aria shifted (expression) repeats)]
                   [(repeats) (syntax-case c () [(_) (loop rest seen label aria shifted width #'#t)] [_ (invalid c)])]
                   [else (invalid c)])))))]
      [_ (syntax-violation 'keyboard:key "expected (keyboard:key what clause ...)" x)])))

(define (key? v) (%key? v))

;; A key written as a string is made once, so drawing every client after
;; every batch makes no new keys.
(define %string-keys (make-hashtable string-hash string=?))

(define (%as-key who v)
  (cond
    [(%key? v) v]
    [(string? v)
     (or (hashtable-ref %string-keys v #f)
         (let ([k (%make-key! who 'name v #f #f #f 1 #f)])
           (hashtable-set! %string-keys v k)
           k))]
    [else (assertion-violation who "not a key" v)]))

(define (%as-keys who v)
  (unless (list? v) (assertion-violation who "not a list of keys" v))
  (map (lambda (k) (%as-key who k)) v))

(define (key-name k)
  (unless (%key? k) (assertion-violation 'keyboard:key-name "not a key" k))
  (and (eq? (%key-kind k) 'name) (%key-value k)))

(define (%make-layout! name layers)
  (when (null? layers)
    (assertion-violation 'keyboard:define-layout "a layout has a layer at least" name))
  (let ([layers (map (lambda (l)
                       (unless (symbol? (car l))
                         (assertion-violation 'keyboard:define-layout "not a layer's name" (car l)))
                       (cons (car l) (map (lambda (r) (%as-keys 'keyboard:define-layout r)) (cdr l))))
                     layers)])
    (let loop ([names (map car layers)])
      (unless (null? names)
        (when (memq (car names) (cdr names))
          (assertion-violation 'keyboard:define-layout "a layer named twice" (car names)))
        (loop (cdr names))))
    (%make-layout name layers)))

(define-syntax define-layout
  (syntax-rules ()
    [(_ id (layer (k ...) ...) ...)
     (define-public id (%make-layout! 'id (list (list 'layer (list k ...) ...) ...)))]))

(define (layout? v) (%layout? v))

(define %row-specs (make-eq-hashtable))

(define (%exported-name owner id)
  (if (member owner '((init) (repl)))
      id
      (string->symbol (format "~{~a~^/~}:~a" owner id))))

(define (%define-row! id keys show)
  (unless (or keys (procedure? show))
    (assertion-violation 'keyboard:define-row "not a procedure" show))
  (let ([name (%exported-name (current-owner) id)])
    (hashtable-set! %row-specs name (%make-row name (and keys (%as-keys 'keyboard:define-row keys)) show))
    name))

(define-syntax define-row
  (lambda (x)
    (define (named? s name) (and (identifier? s) (eq? (syntax->datum s) name)))
    (syntax-case x ()
      [(_ id (k e ...)) (and (identifier? #'id) (named? #'k 'keys))
       #'(define-public id (%define-row! 'id (list e ...) #f))]
      [(_ id (s e)) (and (identifier? #'id) (named? #'s 'show))
       #'(define-public id (%define-row! 'id #f e))]
      [_ (syntax-violation 'keyboard:define-row "expected (keyboard:define-row id (keys key ...)) or (keyboard:define-row id (show procedure))" x)])))

(define (above n)
  (unless (real? n) (assertion-violation 'keyboard:above "not a real number" n))
  (%make-place 'above n))

(define (below n)
  (unless (real? n) (assertion-violation 'keyboard:below "not a real number" n))
  (%make-place 'below n))

;; A row whose show procedure raises or returns what is not a row is
;; reported once, until it shows again, rather than at every draw.
(define %failing '())

(define (%row-failed! name c)
  (unless (memq name %failing)
    (set! %failing (cons name %failing))
    (report c))
  #f)

(define (%keys-of-row spec view)
  (let ([name (%row-name spec)])
    (or (%row-keys spec)
        (guard (c [(not (or (cancelled? c) (and (warning? c) (not (serious-condition? c))))) (%row-failed! name c)])
          (let ([r (views:call-with-view view (lambda () ((%row-show spec) view)))])
            (cond
              [(not r) (set! %failing (remq name %failing)) #f]
              [(and (list? r) (for-all (lambda (k) (or (string? k) (%key? k))) r))
               (let ([ks (%as-keys 'keyboard:define-row r)])
                 (set! %failing (remq name %failing))
                 ks)]
              [else
               (%row-failed! name
                 (condition (make-assertion-violation) (make-who-condition name)
                   (make-message-condition "a row's show procedure returned what is not a list of keys or #f")
                   (make-irritants-condition (list r))))]))))))

(define-record-type (%line %make-line %line?)
  (sealed #t)
  (fields id kind name index keys))

(define (%placed side entries)
  (map car (list-sort (lambda (a b) (< (%place-n (cdr a)) (%place-n (cdr b))))
                      (filter (lambda (e) (eq? (%place-side (cdr e)) side)) entries))))

(define (%row-lines side view)
  (let ([entries (filter (lambda (e) (and (%place? (cdr e)) (hashtable-ref %row-specs (car e) #f)))
                         (tables:entries rows))])
    (fold-right
      (lambda (name lines)
        (let ([ks (%keys-of-row (hashtable-ref %row-specs name #f) view)])
          (if ks
              (cons (%make-line (format "keyboard-row-~a" name) 'row name 0 ks) lines)
              lines)))
      '() (%placed side entries))))

(define (%layout-in view) (views:call-with-view view layout))

(define (%layer-rows l layer)
  (let ([found (and l (assq layer (%layout-layers l)))])
    (if found (cdr found) '())))

(define (%lines board)
  (let* ([view (layout:selected-view)] [l (%layout-in view)] [layer (%current-layer board l)])
    (append (%row-lines 'above view)
            (let loop ([rs (%layer-rows l layer)] [r 0])
              (if (null? rs)
                  '()
                  (cons (%make-line (format "keyboard-layer-~a-~a" layer r) 'layer layer r (car rs))
                        (loop (cdr rs) (fx+ r 1)))))
            (%row-lines 'below view))))

(define-record-type (%board %make-board %board?)
  (sealed #t)
  (fields client (mutable uses?) (mutable reported?) (mutable shown?) (mutable layer) (mutable fingers)
          (mutable latched) (mutable locked) (mutable shift-tapped) (mutable opener) (mutable hide-timer)))

;; A finger is down on a key until its up or cancel. DONE once the key it
;; is on has acted, by a rollover, a repeat or a swipe that hid the
;; keyboard, so its up types nothing more.
(define-record-type (%finger %make-finger %finger?)
  (sealed #t)
  (fields id down-t (mutable spot) (mutable since) (mutable done?) (mutable repeats) (mutable repeat-name)
          (mutable chained?) start-line))

(define-record-type (%spot %make-spot %spot?)
  (sealed #t)
  (fields key line))

(define %boards (make-weak-eq-hashtable))

(define (%board-of client)
  (or (hashtable-ref %boards client #f)
      (let ([b (%make-board client #f #f #f #f '() '() '() #f #f #f)])
        (hashtable-set! %boards client b)
        b)))

(define (%current-layer board l)
  (let ([layer (%board-layer board)])
    (cond
      [(not l) #f]
      [(and layer (assq layer (%layout-layers l))) layer]
      [else (car (car (%layout-layers l)))])))

(define (%modifier-of k) (and (%key? k) (eq? (%key-kind k) 'modifier) (%key-value k)))

(define (%held board except)
  (fold-left
    (lambda (held f)
      (let ([m (%modifier-of (%spot-key (%finger-spot f)))])
        (if (and m (not (eq? f except)) (not (%finger-done? f)) (not (memq m held))) (cons m held) held)))
    '() (%board-fingers board)))

(define (%active board except)
  (let ([held (%held board except)])
    (filter (lambda (m) (or (memq m held) (memq m (%board-latched board)) (memq m (%board-locked board))))
            %modifiers)))

(define (modifiers client)
  (unless (web:client? client) (assertion-violation 'keyboard:modifiers "not a client" client))
  (let ([b (hashtable-ref %boards client #f)])
    (if b (%active b #f) '())))

;; keys names a key's modifiers in the order C- M- S- s-, so a name made
;; here must too.
(define (%split-modifiers name)
  (let loop ([i 0] [found '()])
    (let ([m (and (fx< (fx+ i 2) (string-length name))
                  (char=? (string-ref name (fx+ i 1)) #\-)
                  (case (string-ref name i)
                    [(#\C) 'control]
                    [(#\M) 'meta]
                    [(#\S) 'shift]
                    [(#\s) 'super]
                    [else #f]))])
      (if m
          (loop (fx+ i 2) (cons m found))
          (values found (substring name i (string-length name)))))))

;; Shift gives a key its shifted name when it has one, as a hardware
;; keyboard gives a capital; a character with none stays as it is, and a
;; named key takes S-, as the page names a shifted hardware key.
(define (%compose k mods)
  (let* ([shift? (memq 'shift mods)] [shifted (%key-shifted k)]
         [base (if (and shift? shifted) shifted (%key-value k))])
    (let-values ([(own core) (%split-modifiers base)])
      (let ([all (append own (remq 'shift mods)
                         (if (and shift? (not shifted) (fx> (string-length core) 1)) '(shift) '()))])
        (string-append (if (memq 'control all) "C-" "") (if (memq 'meta all) "M-" "")
                       (if (memq 'shift all) "S-" "") (if (memq 'super all) "s-" "") core)))))

(define (%chain! board except)
  (for-each (lambda (f)
              (when (and (not (eq? f except)) (%modifier-of (%spot-key (%finger-spot f))))
                (%finger-chained?-set! f #t)))
            (%board-fingers board)))

(define (%name-now! board k except)
  (let ([name (%compose k (%active board except))])
    (%board-latched-set! board '())
    (%chain! board except)
    name))

;; A key acts once the state it changes is set, so a key whose command
;; pauses, as M-x does at its prompt, leaves the state as later touches
;; expect it.
(define (%act! board k except)
  (case (if (%key? k) (%key-kind k) k)
    [(name) (list (%name-now! board k except))]
    [(layer) (%board-layer-set! board (%key-value k)) '()]
    [(hide) (%set-shown! board #f) '()]
    [(handle) (%set-shown! board #t) '()]
    [(modifier) (%tap-modifier! board (%key-value k) #f) '()]
    [else '()]))

(define (%press-all! board names)
  (for-each (lambda (name)
              (parameterize ([keys:input-device 'on-screen-keyboard])
                (layout:press-key! (%board-client board) name)))
            names))

;; As Android's double-tap timeout.
(define %double-tap-ms 300)

(define (%tap-modifier! board m down-t)
  (let ([latched (%board-latched board)] [locked (%board-locked board)])
    (cond
      [(memq m locked) (%board-locked-set! board (remq m locked))]
      [(memq m latched)
       (%board-latched-set! board (remq m latched))
       (when (and (eq? m 'shift) down-t (%board-shift-tapped board)
                  (<= (- down-t (%board-shift-tapped board)) %double-tap-ms))
         (%board-locked-set! board (cons m locked)))
       (%board-shift-tapped-set! board #f)]
      [else
       (%board-latched-set! board (cons m latched))
       (when (eq? m 'shift) (%board-shift-tapped-set! board down-t))])))

(define (%ms seconds) (* 1000 seconds))

(define (%modifier-up! board f t)
  (let ([m (%modifier-of (%spot-key (%finger-spot f)))])
    (cond
      [(%finger-chained? f)
       (%board-latched-set! board (remq m (%board-latched board)))
       (%board-locked-set! board (remq m (%board-locked board)))]
      [(>= (- t (%finger-down-t f)) (%ms (long-press-delay)))
       (%board-latched-set! board (remq m (%board-latched board)))
       (unless (memq m (%board-locked board)) (%board-locked-set! board (cons m (%board-locked board))))]
      [else (%tap-modifier! board m (%finger-down-t f))])))

(define (%repeats? k) (and (%key? k) (eq? (%key-kind k) 'name) (%key-repeats? k)))

;; Repeats count from the finger's own clock, so a late report types
;; them late but never past the finger's lift.
(define (%due-repeats! board f t)
  (let ([k (%spot-key (%finger-spot f))])
    (if (and (%repeats? k) (not (%finger-done? f)))
        (let ([held (- t (%finger-since f))] [delay (%ms (long-press-delay))])
          (if (< held delay)
              '()
              (let* ([n (+ 1 (exact (floor (/ (- held delay) (%ms (repeat-interval))))))]
                     [new (- n (%finger-repeats f))])
                (if (<= new 0)
                    '()
                    (let ([name (or (%finger-repeat-name f)
                                    (let ([name (%name-now! board k f)]) (%finger-repeat-name-set! f name) name))])
                      (%finger-repeats-set! f n)
                      (make-list new name))))))
        '())))

;; A key of a layer Tuna has left since it drew it, as when ?123 then 5 come faster than a screen,
;; is taken as the key at the same place of the same row in the layer
;; shown now: the key the fingers know.
(define (%split-last s)
  (let loop ([i (fx- (string-length s) 1)])
    (cond
      [(fx< i 0) (values #f #f)]
      [(char=? (string-ref s i) #\-)
       (values (substring s 0 i) (string->number (substring s (fx+ i 1) (string-length s)) 10))]
      [else (loop (fx- i 1))])))

(define (%prefixed prefix s)
  (let ([n (string-length prefix)])
    (and (fx> (string-length s) n) (string=? prefix (substring s 0 n)) (substring s n (string-length s)))))

(define (%line-number lines line)
  (let loop ([ls lines] [i 0])
    (cond [(null? ls) #f] [(eq? (car ls) line) i] [else (loop (cdr ls) (fx+ i 1))])))

(define (%width-sum ks) (fold-left (lambda (sum k) (+ sum (%key-width k))) 0 ks))

(define (%key-at ks place)
  (let loop ([ks ks] [start 0] [best #f] [best-distance #f])
    (if (null? ks)
        best
        (let* ([k (car ks)] [end (+ start (%key-width k))]
               [distance (cond [(< place start) (- start place)] [(> place end) (- place end)] [else 0])])
          (if (and (not (eq? (%key-kind k) 'gap)) (or (not best) (< distance best-distance)))
              (loop (cdr ks) end k distance)
              (loop (cdr ks) end best best-distance))))))

(define (%spot-at board id x)
  (let ([lines (%lines board)])
    (define (spot k line) (and k (%make-spot k (%line-number lines line))))
    (cond
      [(equal? id "keyboard-handle") (%make-spot 'handle #f)]
      [(%prefixed "keyboard-row-" id)
       => (lambda (rest)
            (let-values ([(name i) (%split-last rest)])
              (let ([line (find (lambda (l) (and (eq? (%line-kind l) 'row) (string=? name (symbol->string (%line-name l)))))
                                lines)])
                (and line i (fx< i (length (%line-keys line))) (spot (list-ref (%line-keys line) i) line)))))]
      [(%prefixed "keyboard-layer-" id)
       => (lambda (rest)
            (let*-values ([(head i) (%split-last rest)] [(layer r) (if head (%split-last head) (values #f #f))])
              (and layer r i
                   (let* ([l (%layout-in (layout:selected-view))]
                          [from (and l (find (lambda (e) (string=? layer (symbol->string (car e)))) (%layout-layers l)))]
                          [from-keys (and from (fx< r (length (cdr from))) (list-ref (cdr from) r))]
                          [shown (filter (lambda (line) (eq? (%line-kind line) 'layer)) lines)])
                     (and from-keys (fx< i (length from-keys)) (pair? shown)
                          (let* ([line (list-ref shown (fxmin r (fx- (length shown) 1)))]
                                 [k (list-ref from-keys i)]
                                 [place (+ (%width-sum (list-head from-keys i))
                                           (* (if (real? x) x 1/2) (%key-width k)))]
                                 [scaled (* place (/ (%width-sum (%line-keys line)) (%width-sum from-keys)))])
                            (spot (if (eq? (%line-name line) (car from)) (and (not (eq? (%key-kind k) 'gap)) k)
                                      (%key-at (%line-keys line) scaled))
                                  line)))))))]
      [else #f])))

;; A swipe down that starts on the extra row hides the keyboard; it is
;; kept to that row, since a swipe on the letters will spell a word.
(define (%swiped-down? board f)
  (let ([start (%finger-start-line f)] [now (%spot-line (%finger-spot f))])
    (and start now (not (%finger-done? f))
         (let ([lines (%lines board)])
           (and (fx< start (length lines))
                (let ([line (list-ref lines start)])
                  (and (eq? (%line-kind line) 'row) (eq? (%line-name line) extra)))
                (fx>= now (fx+ start 2)))))))

(define (%field item name)
  (let ([p (assoc name item)]) (and p (cdr p))))

(define (%check item what ok? v)
  (unless (ok? v) (assertion-violation 'keyboard (string-append "an item whose " what " is wrong") item))
  v)

(define (%time item) (%check item "t" real? (%field item "t")))

(define (%item-finger item) (%check item "finger" fixnum? (%field item "finger")))

(define (%key-id item) (%check item "key" string? (%field item "key")))

(define (%finger-of board id)
  (find (lambda (f) (eqv? (%finger-id f) id)) (%board-fingers board)))

(define (%drop-finger! board f)
  (%board-fingers-set! board (remq f (%board-fingers board))))

;; A key is typed at its finger's up, or when another finger goes down
;; first, so keys rolled over come in the order they were pressed.
(define (%down! board item)
  (let* ([id (%item-finger item)] [t (%time item)] [spot (%spot-at board (%key-id item) (%field item "x"))])
    (let ([old (%finger-of board id)]) (when old (%drop-finger! board old)))
    (when spot
      (let ([names (fold-left
                     (lambda (names f)
                       (let ([k (%spot-key (%finger-spot f))])
                         (if (or (%finger-done? f) (%modifier-of k))
                             names
                             (begin
                               (%finger-done?-set! f #t)
                               (append names (if (fx> (%finger-repeats f) 0) '() (%act! board k f)))))))
                     '() (%board-fingers board))])
        (%board-fingers-set! board
          (append (%board-fingers board) (list (%make-finger id t spot t #f 0 #f #f (%spot-line spot)))))
        (%press-all! board names)))))

(define (%move-to! board f spot t)
  (unless (and (eq? (%spot-key spot) (%spot-key (%finger-spot f))) (eqv? (%spot-line spot) (%spot-line (%finger-spot f))))
    (%finger-spot-set! f spot)
    (when (fx= (%finger-repeats f) 0) (%finger-since-set! f t)))
  (when (%swiped-down? board f)
    (%finger-done?-set! f #t)
    (%set-shown! board #f)))

(define (%move! board item)
  (let ([f (%finger-of board (%item-finger item))] [points (%field item "points")])
    (unless (vector? points) (assertion-violation 'keyboard "an item whose points are wrong" item))
    (when f
      (let ([names (fold-left
                     (lambda (names p)
                       (unless (and (vector? p) (fx= (vector-length p) 4) (string? (vector-ref p 0)) (real? (vector-ref p 3)))
                         (assertion-violation 'keyboard "an item whose points are wrong" item))
                       (let ([spot (%spot-at board (vector-ref p 0) (vector-ref p 1))] [t (vector-ref p 3)])
                         (when spot (%move-to! board f spot t))
                         (append names (%due-repeats! board f t))))
                     '() (vector->list points))])
        (%press-all! board names)))))

(define (%hold! board item)
  (let ([f (%finger-of board (%item-finger item))])
    (when f (%press-all! board (%due-repeats! board f (%time item))))))

(define (%up! board item)
  (let ([f (%finger-of board (%item-finger item))] [t (%time item)])
    (when f
      (let ([spot (let ([id (%field item "key")]) (and (string? id) (%spot-at board id (%field item "x"))))])
        (when spot (%move-to! board f spot t)))
      (let ([repeated (%due-repeats! board f t)])
        (%drop-finger! board f)
        (%press-all! board
          (let ([k (%spot-key (%finger-spot f))])
            (cond
              [(%finger-done? f) repeated]
              [(%modifier-of k) (%modifier-up! board f t) '()]
              [(fx> (%finger-repeats f) 0) repeated]
              [else (%act! board k #f)])))))))

(define (%cancel! board item)
  (let ([f (%finger-of board (%item-finger item))])
    (when f (%drop-finger! board f))))

(define (%press! board item)
  (let ([spot (%spot-at board (%key-id item) 1/2)])
    (when spot (%press-all! board (%act! board (%spot-key spot) #f)))))

(define (%device! board item)
  (let ([coarse (%field item "coarse")] [fine (%field item "fine")] [chosen (%field item "chosen")])
    (let ([uses? (if (boolean? chosen) chosen (and (eq? coarse #t) (not (eq? fine #t))))])
      (%set-uses! board uses?)
      (%board-reported?-set! board #t))))

(define (%set-uses! board uses?)
  (unless (eq? uses? (%board-uses? board))
    (%board-uses?-set! board uses?)
    (%board-fingers-set! board '())
    (%set-shown! board uses?)))

(define (%handle client item)
  (let ([board (%board-of client)] [action (%field item "action")])
    (cond
      [(equal? action "device") (%device! board item)]
      [(not (%board-uses? board)) (void)]
      [(equal? action "down") (%down! board item)]
      [(equal? action "move") (%move! board item)]
      [(equal? action "hold") (%hold! board item)]
      [(equal? action "up") (%up! board item)]
      [(equal? action "cancel") (%cancel! board item)]
      [(equal? action "press") (%press! board item)]
      [else (assertion-violation 'keyboard "an item with no action" item)])))

(define (%stop-hide-timer! board)
  (let ([t (%board-hide-timer board)])
    (when t
      (%board-hide-timer-set! board #f)
      (timers:cancel! t))))

(define (%set-shown! board shown?)
  (%stop-hide-timer! board)
  (%board-opener-set! board #f)
  (%board-shown?-set! board (and shown? (%board-uses? board)))
  (unless (%board-shown? board) (%board-fingers-set! board '())))

(define (%check-client who client)
  (unless (web:client? client) (assertion-violation who "not a client" client)))

(define (show! client)
  (%check-client 'keyboard:show! client)
  (%set-shown! (%board-of client) #t))

(define (hide! client)
  (%check-client 'keyboard:hide! client)
  (%set-shown! (%board-of client) #f))

(define (shown? client)
  (%check-client 'keyboard:shown? client)
  (let ([b (hashtable-ref %boards client #f)]) (and b (%board-shown? b))))

(define (uses? client)
  (%check-client 'keyboard:uses? client)
  (let ([b (hashtable-ref %boards client #f)]) (and b (%board-uses? b))))

;; A prompt shows the keyboard on the client whose input started it,
;; unless that input came from a hardware keyboard, as Emacs reads
;; last-event-device. Its end hides only what its start showed, after
;; 0.1 s, so a prompt that follows at once keeps the keyboard up.
(define (%opened! opener)
  (let ([client (web:current-client)])
    (when client
      (let ([board (hashtable-ref %boards client #f)])
        (when (and board (%board-uses? board) (not (eq? (keys:last-input-device client) 'keyboard)))
          (cond
            [(not (%board-shown? board))
             (%set-shown! board #t)
             (%board-opener-set! board opener)]
            [(%board-hide-timer board)
             (%stop-hide-timer! board)
             (%board-opener-set! board opener)]))))))

(define (%closed! opener)
  (let-values ([(clients boards) (hashtable-entries %boards)])
    (vector-for-each
      (lambda (board)
        (when (and (eq? (%board-opener board) opener) (not (%board-hide-timer board)))
          (%board-hide-timer-set! board
            (call-as-owner %self
              (lambda ()
                (timers:run-after 0.1
                  (lambda ()
                    (%board-hide-timer-set! board #f)
                    (when (eq? (%board-opener board) opener)
                      (%set-shown! board #f)))))))))
      boards)))

(define (%search-ended search cancelled?) (%closed! search))

(define (%hide-on-hardware-key press client k)
  (when (eq? (keys:input-device) 'keyboard)
    (let ([board (hashtable-ref %boards client #f)])
      (when (and board (%board-shown? board))
        (%set-shown! board #f))))
  (press client k))

(define (%view-wants-keyboard? view)
  (let ([wants (views:call-with-view view keys:on-screen-keyboard)])
    (cond
      [(eq? wants 'always) #t]
      [(procedure? wants) (and (wants view) #t)]
      [else (let ([p (views:point view)]) (not (buffers:refuses-text? (views:buffer view) p p)))])))

;; A tap that does not show the keyboard leaves it as it is: read-only
;; buffers such as dired's are driven by keys.
(define (%after-tap command)
  (let ([client (web:current-client)] [event (keys:command-event)])
    (when (and client event (tables:ref tap-commands command #f))
      (let ([board (hashtable-ref %boards client #f)] [view (views:posn-view (keys:event-start event))])
        (when (and board (%board-uses? board) (not (%board-shown? board)) view (%view-wants-keyboard? view))
          (%set-shown! board #t))))))

(define (%forget-client! client)
  (let ([board (hashtable-ref %boards client #f)])
    (when board
      (%stop-hide-timer! board)
      (hashtable-delete! %boards client))))

(define (%modifier-state board m held)
  (cond
    [(memq m held) "held"]
    [(memq m (%board-locked board)) "locked"]
    [(memq m (%board-latched board)) "latched"]
    [else #f]))

(define (%default-label k shift?)
  (case (%key-kind k)
    [(name) (if (and shift? (%key-shifted k)) (%key-shifted k) (%key-value k))]
    [(modifier) (case (%key-value k) [(control) "Ctrl"] [(meta) "Meta"] [(super) "Super"] [else "Shift"])]
    [(layer) (symbol->string (%key-value k))]
    [(hide) "Hide"]
    [else ""]))

(define (%label k shift?)
  (cond
    [(and shift? (%key-shifted k)) (%key-shifted k)]
    [(%key-label k)]
    [else (%default-label k shift?)]))

(define (%character-key? k)
  (and (eq? (%key-kind k) 'name)
       (let ([v (%key-value k)]) (or (fx= (string-length v) 1) (string=? v "SPC")))))

(define (%width-text k) (number->string (inexact (%key-width k))))

;; A look procedure that raises is reported once, rather than at every
;; draw.
(define %failing-looks '())

(define (%look client k)
  (exists (lambda (e)
            (guard (c [(not (cancelled? c))
                       (unless (memq (car e) %failing-looks)
                         (set! %failing-looks (cons (car e) %failing-looks))
                         (report c))
                       #f])
              (let ([look ((cdr e) client k)])
                (and (symbol? look) (symbol->string look)))))
          (tables:entries key-looks)))

(define (%draw-key board k id mods held quit-keys)
  (if (eq? (%key-kind k) 'gap)
      (haml (:span.keyboard-gap ([aria-hidden "true"] [style "--keyboard-key-width:" (%width-text k)])))
      (let* ([shift? (and (memq 'shift mods) #t)] [label (%label k shift?)]
             [m (%modifier-of k)] [state (and m (%modifier-state board m held))]
             [name (and (eq? (%key-kind k) 'name) (%compose k mods))]
             [aria (let ([a (%key-aria-label k)])
                     (cond
                       [(and a state) (string-append a ", " state)]
                       [(and m state) (string-append (%default-label k #f) ", " state)]
                       [else a]))])
        (haml (:button.keyboard-key
                ([type "button"] [tabindex "-1"] [id id]
                 [class (and (not (%character-key? k)) "keyboard-function-key")]
                 [style "--keyboard-key-width:" (%width-text k)]
                 [data-preserve-attr "data-pressed"]
                 [data-keyboard-label (and (%character-key? k) (string? label) (fx= (string-length label) 1) label)]
                 [aria-label aria]
                 [aria-pressed (and m (if state "true" "false"))]
                 [data-keyboard-modifier state]
                 [data-keyboard-quit (and name (member name quit-keys) #t)]
                 [data-keyboard-repeats (%repeats? k)]
                 [data-keyboard-look (%look (%board-client board) k)])
                (:span.keyboard-label label))))))

(define (%draw-line board line mods held quit-keys)
  (haml (:div.keyboard-row ([id (%line-id line)])
          (let loop ([ks (%line-keys line)] [i 0])
            (if (null? ks)
                '()
                (cons (%draw-key board (car ks) (format "~a-~a" (%line-id line) i) mods held quit-keys)
                      (loop (cdr ks) (fx+ i 1))))))))

(define (%draw-lines board lines)
  (let ([mods (%active board #f)] [held (%held board #f)] [quit-keys (keys:page-quit-keys (%board-client board))])
    (let loop ([lines lines])
      (cond
        [(null? lines) '()]
        [(eq? (%line-kind (car lines)) 'layer)
         (let-values ([(layer rest) (partition (lambda (l) (eq? (%line-kind l) 'layer)) lines)])
           (cons (haml (:div.keyboard-layer ([id (format "keyboard-layer-~a" (%line-name (car layer)))])
                         (map (lambda (l) (%draw-line board l mods held quit-keys)) layer)))
                 (loop rest)))]
        [else (cons (%draw-line board (car lines) mods held quit-keys) (loop (cdr lines)))]))))

(define (%draw client)
  (let ([board (hashtable-ref %boards client #f)])
    (and board (%board-uses? board)
         (haml (:div.keyboard ([id "keyboard"] [data-shown (%board-shown? board)] [data-haptics (haptics?)])
                 (:div.keyboard-keys (%draw-lines board (%lines board)))
                 (:button.keyboard-handle ([type "button"] [tabindex "-1"] [id "keyboard-handle"] [aria-label "Show keyboard"])))))))

(define (%current-board who)
  (let ([client (web:current-client)])
    (unless client (error who "no client ran this command"))
    (%board-of client)))

(commands:define-command (toggle-shown)
  "Shows the on-screen keyboard on the device that ran this command, or hides it."
  (let ([board (%current-board 'keyboard:toggle-shown)])
    (unless (%board-uses? board)
      (error 'keyboard:toggle-shown "this device does not use the on-screen keyboard; keyboard:toggle-device turns it on"))
    (%set-shown! board (not (%board-shown? board)))))

(commands:define-command (toggle-device)
  "Turns the on-screen keyboard on or off for the device that ran this command; the device keeps the choice."
  (let* ([board (%current-board 'keyboard:toggle-device)] [on? (not (%board-uses? board))])
    (%set-uses! board on?)
    (web:call-page! (%board-client board) "keyboard-choose" on?)))

(define-row extra
  (keys (key "ESC" (label "Esc") (aria-label "Escape"))
        (key "TAB" (label "Tab"))
        (key (modifier super) (label "Super"))
        (key "<left>" (label "←") (aria-label "Left") (repeats))
        (key "<down>" (label "↓") (aria-label "Down") (repeats))
        (key "<up>" (label "↑") (aria-label "Up") (repeats))
        (key "<right>" (label "→") (aria-label "Right") (repeats))
        (key hide (label "⌄") (aria-label "Hide keyboard"))))

(tables:set! rows extra (above 10))
(tables:set! tap-commands editing:mouse-set-point)
(tables:set! layout:below-screen 'keyboard %draw)
(tables:set! web:input-handlers "keyboard" %handle)
(tables:set! web:stylesheets 'keyboard "keyboard/keyboard.css")
(tables:set! web:scripts 'keyboard "keyboard/keyboard.js")
(hooks:add! minibuffer:prompt-started %opened!)
(hooks:add! minibuffer:prompt-ended %closed!)
(hooks:add! isearch:started %opened!)
(hooks:add! isearch:ended %search-ended)
(hooks:add! commands:after-command %after-tap)
(hooks:add! web:client-removed %forget-client!)
(advice-add! keys:press! %hide-on-hardware-key)

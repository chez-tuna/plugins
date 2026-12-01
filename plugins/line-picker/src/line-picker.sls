#!tuna
(import (minibuffer) (completion) (buffers) (commands) (document) (editing) (faces) (jobs) (jump-history) (keys)
        (views) (search) (isearch) (web) (projects) (files) (line-picker lines) (options) (tables) (saved))

(saved:define-saved line-history '() (lambda (v) (and (list? v) (for-all string? v))))

(saved:define-saved lines-in-buffers-history '() (lambda (v) (and (list? v) (for-all string? v))))

(saved:define-saved goto-line-history '() (lambda (v) (and (list? v) (for-all string? v))))

(options:define-option start-from-top? #f boolean?
  "When true, M-s l lists lines from the first; otherwise from point's line, wrapping. C-u M-s l does the other for one read.")

(completion:define-category line-category "Lines of buffers, each valued by its line's start in its source's buffer.")

(jobs:define-worker (%split-lines input emit receive)
  (import (document) (line-picker lines))
  (let-values ([(doc atoms first from-top?) (apply values input)])
    (let ([last (last-line doc)])
      (define (emit-lines! from to)
        (let loop ([k from] [atoms (atoms-from atoms (document:line-start doc from))])
          (when (fx<= k to)
            (let ([upto (fxmin to (fx+ k 999))])
              (let-values ([(lines atoms) (line-candidates doc atoms k upto)])
                (let ([kept (non-blank lines)])
                  (unless (fx= (vector-length kept) 0) (emit kept)))
                (loop (fx+ upto 1) atoms))))))
      (if from-top?
          (emit-lines! 1 last)
          (let ([first (fxmin first last)])
            (emit-lines! first last)
            (emit-lines! 1 (fx- first 1)))))))

(define (%preview view)
  (completion:buffer-place-preview view
    (lambda (view ranges)
      (parameterize ([jump-history:place-ranges (and (pair? ranges) ranges)])
        (jump-history:after-jump view)))))

;; A line whose candidate holds an atom's text maps characters to
;; positions one to one only before the atom, so its row draws plain and
;; the read lands at the leftmost match before the atom, or at the
;; line's start.
(define (%line-source b atoms point-line from-top? title show end)
  (let* ([doc (buffers:document b)] [version (buffers:version b)]
         [width (string-length (number->string (last-line doc)))] [chars (document:unit characters)])
    (define total (document:offset doc (document:length doc) chars))
    (define (position-after p n)
      (let ([o (fx+ (document:offset doc p chars) n)]) (and (fx<= o total) (document:position doc o chars))))
    (define (now p) (or (buffers:map-position b p version) p))
    (define (faces text p)
      (let ([at (buffers:map-position b p version)] [current (buffers:document b)] [n (string-length text)])
        (if (not at)
            '()
            (let ([base (document:offset current at chars)])
              (if (fx> (fx+ base n) (document:offset current (document:length current) chars))
                  '()
                  (let ([end (document:position current (fx+ base n) chars)])
                    (if (not (string=? (document:text current at end) text))
                        '()
                        (let ([offset (lambda (q) (fx- (document:offset current (fxmax at (fxmin end q)) chars) base))])
                          (fold-right
                            (lambda (layer acc)
                              (append (map (lambda (s) (list (offset (car s)) (offset (cadr s)) (caddr s)))
                                           (buffers:spans layer at end))
                                      acc))
                            '() (buffers:layers b))))))))))
    (define (prefix text p)
      (let* ([line (document:line doc p)] [digits (number->string line)])
        (cons (if (fx< line point-line) faces:warning faces:shadow)
              (string-append (make-string (fx- width (string-length digits)) #\space) digits))))
    (define (lookup p spans)
      (let* ([atom (let ([after (atoms-from atoms p)]) (and (pair? after) (caar after)))]
             [ranges (fold-right
                       (lambda (s acc)
                         (let ([from (position-after p (car s))] [to (position-after p (cadr s))])
                           (if (or (not to) (and atom (fx< atom to))) acc (cons (list (now from) (now to)) acc))))
                       '() (list-sort (lambda (a b) (fx< (car a) (car b))) spans))])
        (cons* b (if (null? ranges) (now p) (caar ranges)) ranges)))
    (completion:source
      (job %split-lines (list doc atoms point-line from-top?))
      (in-order)
      (title title)
      (category line-category)
      (faces faces)
      (prefix prefix)
      (lookup lookup)
      (preview show end))))

(define (%read-line)
  (let* ([from-top? (if (commands:prefix-argument) (not (start-from-top?)) (start-from-top?))]
         [view (views:current)] [b (views:buffer view)] [doc (buffers:document b)]
         [atoms (buffers:atom-texts doc 0 (document:length doc))]
         [search (isearch:current (web:current-client))]
         [initial (and search (search:query-text (isearch:search-query search)))])
    (when (no-lines? doc atoms)
      (error 'line-picker:line "No lines"))
    (when search (isearch:end! search))
    (let-values ([(show end) (%preview view)])
      (let ([source (%line-source b atoms (document:line doc (views:point view)) from-top? #f show end)])
        (cdr (minibuffer:call-with-setup
               (lambda (p) (when initial (minibuffer:set-input! p initial)))
               (lambda () (completion:read-with-input-history (if from-top? "Go to line from top: " "Go to line: ")
                                                              (list source) line-history))))))))

(commands:define-command (line [place (%read-line)])
  "Moves point to PLACE, a pair of a position and the buffer ranges of the matches there, as M-s l reads it from the current buffer: the first match's start on the line chosen, or the line's start. Bound in isearch's keymap, it ends the search and starts the read with the search's text. Records the place point left in jump-history, then calls jump-history:after-jump with the matches as the place's ranges."
  (unless (and (pair? place) (fixnum? (car place)))
    (assertion-violation 'line-picker:line "not a position and its matches" place))
  (let* ([view (views:current)] [left (views:point view)])
    (views:set-point! view (car place))
    (jump-history:push! (views:buffer view) left)
    (parameterize ([jump-history:place-ranges (and (pair? (cdr place)) (cdr place))])
      (jump-history:after-jump view))))

;; A name starting with * is the program's own buffer, so it comes after
;; the user's, as Consult sorts them.
(define (%buffer-order a b)
  (let ([x (buffers:name a)] [y (buffers:name b)])
    (define (starred? name) (and (fx> (string-length name) 0) (char=? (string-ref name 0) #\*)))
    (if (eq? (starred? x) (starred? y)) (string<? x y) (not (starred? x)))))

(define (%searched-buffers current all?)
  (let* ([project (and (not all?) (projects:find (files:directory current)))]
         [shown (filter (lambda (b) (not (buffers:internal-name? (buffers:name b))))
                        (if project (projects:buffers project) (buffers:all)))]
         [sorted (list-sort %buffer-order shown)])
    (values (if (memq current sorted) (cons current (remq current sorted)) sorted) project)))

(define (%read-line-in-buffers)
  (let* ([view (views:current)] [search (isearch:current (web:current-client))]
         [initial (and search (search:query-text (isearch:search-query search)))])
    (let-values ([(taken project) (%searched-buffers (views:buffer view) (and (commands:prefix-argument) #t))])
      (when search (isearch:end! search))
      (let-values ([(show end) (%preview view)])
        (let ([sources (map (lambda (b)
                              (let ([doc (buffers:document b)])
                                (%line-source b (buffers:atom-texts doc 0 (document:length doc)) 0 #t (buffers:name b) show end)))
                            taken)]
              [n (length taken)])
          (minibuffer:call-with-setup
            (lambda (p) (when initial (minibuffer:set-input! p initial)))
            (lambda ()
              (completion:read-with-input-history
                (format "Go to line (~a buffer~a~a): " n (if (fx= n 1) "" "s")
                        (if project (string-append ", Project " (projects:name project)) ""))
                sources lines-in-buffers-history))))))))

(commands:define-command (lines-in-buffers [place (%read-line-in-buffers)])
  "Goes to PLACE, a pair of a buffer and a pair of a position in it and the ranges of the matches there, as M-s L reads it from the lines of the current buffer's project's buffers, or of every buffer with C-u or outside a project: the first match's start on the line chosen, or the line's start. Goes there with jump-history:jump-to. Bound in isearch's keymap, it ends the search and starts the read with the search's text."
  (unless (and (pair? place) (buffers:buffer? (car place)) (pair? (cdr place)) (fixnum? (cadr place)))
    (assertion-violation 'line-picker:lines-in-buffers "not a buffer and a place in it" place))
  (jump-history:jump-to (car place) (cadr place) (and (pair? (cddr place)) (cddr place))))

(define (%digits text)
  (and (not (string=? text "")) (for-all (lambda (c) (char<=? #\0 c #\9)) (string->list text)) (string->number text 10)))

(define (%line-and-column text)
  (let ([colon (let loop ([i 0])
                 (cond
                   [(fx= i (string-length text)) #f]
                   [(char=? (string-ref text i) #\:) i]
                   [else (loop (fx+ i 1))]))])
    (let ([line-and-column
           (if colon
               (let ([line (%digits (substring text 0 colon))]
                     [column (let ([after (substring text (fx+ colon 1) (string-length text))])
                               (if (string=? after "") 0 (%digits after)))])
                 (and line column (cons line column)))
               (let ([n (string->number text 10)])
                 (and n (real? n) (cons n 0))))])
      (if line-and-column (values #t line-and-column) (values #f "Please enter a number")))))

(define (%read-line-and-column)
  (let* ([view (views:current)] [current (document:line (buffers:document (views:buffer view)) (views:point view))]
         [line-and-column (minibuffer:read-parsed (string-append "Go to line (default " (number->string current) "): ")
                                                  %line-and-column goto-line-history (number->string current))])
    (values (car line-and-column) (cdr line-and-column))))

;; As in Emacs, C-u alone is not a line number, so the line is read.
(define (%goto-line-arguments)
  (let ([p (commands:prefix-argument)])
    (if (and p (not (pair? p))) (values (commands:prefix-number) 0) (%read-line-and-column))))

(commands:define-command (goto-line [(line column) (%goto-line-arguments)])
  "Moves point to column COLUMN of line LINE of the current view's buffer, counting lines from 1 and columns from 0; a line past the last goes to the end, and a column past the line's end to the end of the line. Records the place point left in jump-history when point moves, then calls jump-history:after-jump."
  (unless (and (integer? line) (exact? line))
    (assertion-violation 'line-picker:goto-line "not an exact integer" line))
  (unless (and (integer? column) (exact? column) (>= column 0))
    (assertion-violation 'line-picker:goto-line "not an exact non-negative integer" column))
  (let* ([view (views:current)] [left (views:point view)])
    (views:set-point! view (editing:line-position (views:buffer view) line column))
    (unless (fx= (views:point view) left)
      (jump-history:push! (views:buffer view) left view))
    (jump-history:after-jump view)))

(tables:set! completion:category-default-styles line-category (list completion:substring))
(keys:bind! keys:global "M-s l" line)
(keys:bind! keys:global "M-s L" lines-in-buffers)
(keys:bind! keys:global "M-g g" goto-line)
(keys:bind! keys:global "M-g M-g" goto-line)
(keys:bind! isearch:keymap "M-s l" line)
(keys:bind! isearch:keymap "M-s L" lines-in-buffers)

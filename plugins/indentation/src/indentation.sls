#!tuna
(import (buffers) (document) (modes) (views) (commands) (hooks) (options) (tables))

(tables:define-table indenters
  "Maps a major mode to its indenter, a procedure of a buffer and the start of a line's text that returns the column for that text, the columns it may take in ascending order, the last written, or #f to leave the line as it is.")

(tables:define-table region-indenters
  "Maps a major mode to the indenter that indentation:lines! asks in place of the mode's indenter, a procedure as an indenter is.")

(options:define-option use-tabs? #f boolean?
  "Whether indentation is written with tabs as far as they reach, then spaces; read in the buffer's scope.")

(options:define-option step 4 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "The columns one level of indentation takes, read by indenters and the commands that move lines by a level; read in the buffer's scope.")

(options:define-option guess-step? #t boolean?
  "Whether a buffer taking a major mode with an entry in indentation:step-guessers sets indentation:step locally to the step the entry reads from its text.")

(tables:define-table step-guessers
  "Maps a major mode to a procedure of a buffer that returns the step its text is indented by, or #f.")

(define-condition-type &indenter-error &assertion %make-indenter-error indenter-error?)

(define (blank? v) (or (eqv? v #\space) (eqv? v #\tab)))

(define (blanks-end doc start end)
  (unless (document? doc)
    (assertion-violation 'indentation:blanks-end "not a document" doc))
  (unless (and (fixnum? start) (fixnum? end) (fx<= 0 start end (document:length doc)))
    (assertion-violation 'indentation:blanks-end "not a range in the document" start end))
  (let loop ([p start])
    (if (and (fx< p end) (blank? (document:token doc p))) (loop (fx+ p 1)) p)))

(define (blanks-start doc start end)
  (unless (document? doc)
    (assertion-violation 'indentation:blanks-start "not a document" doc))
  (unless (and (fixnum? start) (fixnum? end) (fx<= 0 start end (document:length doc)))
    (assertion-violation 'indentation:blanks-start "not a range in the document" start end))
  (let loop ([p end])
    (if (and (fx> p start) (blank? (document:token doc (fx- p 1)))) (loop (fx- p 1)) p)))

(define (%tab-width buffer) (buffers:with-buffer buffer (views:tab-width)))

;; As Emacs's indent-to: from one column to another, tabs as far as they
;; reach when use-tabs? is true, then spaces.
(define (%blanks buffer from to)
  (let ([width (%tab-width buffer)])
    (if (and (buffers:with-buffer buffer (use-tabs?)) (fx> (fxquotient to width) (fxquotient from width)))
        (string-append (make-string (fx- (fxquotient to width) (fxquotient from width)) #\tab)
                       (make-string (fxremainder to width) #\space))
        (make-string (fxmax 0 (fx- to from)) #\space))))

(module %internals
  (check-main-thread check-buffer check-position indenter-of region-indenter-of line-text-start indentation-end line-end?
   fallback-column indent-line! non-empty-line-above)

  (define main-thread (get-thread-id))

  (define (check-main-thread who)
    (unless (fx= (get-thread-id) main-thread)
      (assertion-violation who "not on the main thread")))

  (define (check-buffer who v)
    (unless (buffers:buffer? v)
      (assertion-violation who "not a buffer" v)))

  (define (check-position who buffer p)
    (unless (and (fixnum? p) (fx<= 0 p (document:length (buffers:document buffer))))
      (assertion-violation who "not a position in the buffer" p)))

  (define (indenter-of mode)
    (let loop ([modes (modes:ancestry mode)])
      (cond
        [(null? modes) #f]
        [(tables:ref indenters (car modes) #f)]
        [else (loop (cdr modes))])))

  ;; A mode's own indenter beats a region indenter it would inherit, since
  ;; that one is written for its ancestor's indenter.
  (define (region-indenter-of mode)
    (let loop ([modes (modes:ancestry mode)])
      (cond
        [(null? modes) #f]
        [(tables:ref region-indenters (car modes) #f)]
        [(tables:ref indenters (car modes) #f)]
        [else (loop (cdr modes))])))

  ;; A line starts before the openings of nodes that begin on it, as a
  ;; file buffer's first line starts before its root node.
  (define (line-text-start doc line)
    (let ([n (document:length doc)])
      (let loop ([p (document:line-start doc line)])
        (let ([t (and (fx< p n) (document:token doc p))])
          (if (and t (document:node? t) (not (document:atom? t)))
              (loop (fx+ p 1))
              p)))))

  (define (indentation-end doc start) (blanks-end doc start (document:length doc)))

  (define (line-end? doc p)
    (or (fx= p (document:length doc))
        (let ([t (document:token doc p)])
          (or (eqv? t #\newline) (eq? t 'close)))))

  (define (fallback-column buffer line)
    (let ([doc (buffers:document buffer)])
      (let loop ([line (fx- line 1)])
        (if (fx< line 1)
            0
            (let ([e (indentation-end doc (line-text-start doc line))])
              (if (line-end? doc e)
                  (loop (fx- line 1))
                  (document:column doc e (%tab-width buffer))))))))

  (define (non-empty-line-above doc line)
    (let loop ([line (fx- line 1)])
      (cond
        [(fx< line 1) #f]
        [(line-end? doc (line-text-start doc line)) (loop (fx- line 1))]
        [else line])))

  (define (indent-line! buffer start column place)
    (let* ([doc (buffers:document buffer)]
           [end (indentation-end doc start)]
           [inside (fold-left
                     (lambda (acc view)
                       (fold-left
                         (lambda (acc c)
                           (let ([p (views:cursor-point c)])
                             (if (fx<= start p end) (cons (list view c p) acc) acc)))
                         acc (views:cursors view)))
                     '() (views:showing buffer))])
      ;; As Emacs, a line whose text already starts at the column keeps
      ;; its blanks, tabs included.
      (let ([text (if (fx= (document:column doc end (%tab-width buffer)) column)
                      end
                      (let ([blanks (%blanks buffer 0 column)])
                        (buffers:replace! buffer start end blanks)
                        (fx+ start (string-length blanks))))])
        (for-each
          (lambda (entry)
            (let-values ([(view c p) (apply values entry)])
              (when (memq c (views:cursors view))
                (views:set-cursor! c (place p text) (views:cursor-mark c)))))
          inside)))))

(import %internals)

(define (indenter mode)
  (unless (symbol? mode)
    (assertion-violation 'indentation:indenter "not a mode" mode))
  (indenter-of mode))

(define (%raise-indenter-error who message irritants . inner)
  (raise (apply condition (%make-indenter-error) (make-who-condition who)
           (make-message-condition message) (make-irritants-condition irritants) inner)))

(define (%column? v) (and (fixnum? v) (fx>= v 0)))

(define (%levels? v)
  (and (pair? v) (list? v) (for-all %column? v)
       (let loop ([v v]) (or (null? (cdr v)) (and (fx< (car v) (cadr v)) (loop (cdr v)))))))

(define (%found who buffer start found-of)
  (let* ([mode (modes:major-mode buffer)] [found (found-of mode)])
    (if found
        (let ([column (guard (c [(and (condition? c) (not (cancelled? c)))
                                 (%raise-indenter-error who
                                   (format "the indenter of ~s raised: ~a" mode
                                     (call-with-string-output-port (lambda (p) (display-condition c p))))
                                   (list found) c)]
                                [(not (cancelled? c))
                                 (%raise-indenter-error who (format "the indenter of ~s raised: ~s" mode c) (list found))])
                        (found buffer start))])
          (unless (or (not column) (%column? column) (%levels? column))
            (%raise-indenter-error who "the indenter returned neither a column, an ascending list of columns nor #f"
              (list found column)))
          column)
        (fallback-column buffer (document:line (buffers:document buffer) start)))))

(define (%indent! who buffer position place found-of)
  (let* ([doc (buffers:document buffer)]
         [start (line-text-start doc (document:line doc position))]
         [found (%found who buffer start found-of)])
    (when found
      (indent-line! buffer start (if (pair? found) (car (last-pair found)) found) place))))

(define (line! buffer position)
  (check-main-thread 'indentation:line!)
  (check-buffer 'indentation:line! buffer)
  (check-position 'indentation:line! buffer position)
  (%indent! 'indentation:line! buffer position (lambda (p text) text) indenter-of))

(define (%levels who buffer position)
  (let* ([doc (buffers:document buffer)] [found (%found who buffer (line-text-start doc (document:line doc position)) indenter-of)])
    (cond
      [(not found) '()]
      [(pair? found) found]
      [else (list found)])))

(define (levels buffer position)
  (check-main-thread 'indentation:levels)
  (check-buffer 'indentation:levels buffer)
  (check-position 'indentation:levels buffer position)
  (%levels 'indentation:levels buffer position))

;; As Emacs's python-indent--previous-level, the levels wrap, so stepping
;; back from the shallowest reaches every level again.
(define (previous-level buffer position)
  (check-main-thread 'indentation:previous-level)
  (check-buffer 'indentation:previous-level buffer)
  (check-position 'indentation:previous-level buffer position)
  (let ([columns (%levels 'indentation:previous-level buffer position)])
    (and (pair? columns)
         (let* ([doc (buffers:document buffer)]
                [column (document:column doc (indentation-end doc (line-text-start doc (document:line doc position)))
                          (%tab-width buffer))]
                [below (filter (lambda (level) (fx< level column)) columns)])
           (car (last-pair (if (null? below) columns below)))))))

(define (text-start doc line)
  (unless (document? doc)
    (assertion-violation 'indentation:text-start "not a document" doc))
  (unless (and (fixnum? line) (fx<= 1 line (document:line doc (document:length doc))))
    (assertion-violation 'indentation:text-start "not a line of the document" line))
  (line-text-start doc line))

(define (line-to! buffer position column)
  (check-main-thread 'indentation:line-to!)
  (check-buffer 'indentation:line-to! buffer)
  (check-position 'indentation:line-to! buffer position)
  (unless (and (fixnum? column) (fx>= column 0))
    (assertion-violation 'indentation:line-to! "not a column" column))
  (let ([doc (buffers:document buffer)])
    (indent-line! buffer (line-text-start doc (document:line doc position)) column (lambda (p text) text))))

;; Empty lines stay empty, as Emacs's indent-region leaves them, so
;; indenting a range adds no trailing blanks. Each cursor keeps its place,
;; as Emacs's indent-region keeps point with save-excursion: in the
;; indentation it stays before the blanks a line gains.
(define lines!
  (case-lambda
    [(buffer)
     (check-buffer 'indentation:lines! buffer)
     (lines! buffer 0 (document:length (buffers:document buffer)))]
    [(buffer start end)
     (check-main-thread 'indentation:lines!)
     (check-buffer 'indentation:lines! buffer)
     (check-position 'indentation:lines! buffer start)
     (check-position 'indentation:lines! buffer end)
     (let* ([doc (buffers:document buffer)]
            [first (document:line doc (fxmin start end))]
            [last (document:line doc (fxmax start end))])
       (do ([line first (fx+ line 1)]) ((fx> line last))
         (let ([s (line-text-start (buffers:document buffer) line)])
           (unless (line-end? (buffers:document buffer) s)
             (%indent! 'indentation:lines! buffer s fxmin region-indenter-of)))))]))

(define (column buffer position)
  (check-buffer 'indentation:column buffer)
  (document:column (buffers:document buffer) position (%tab-width buffer)))

(define (column-position buffer line column)
  (check-buffer 'indentation:column-position buffer)
  (document:column-position (buffers:document buffer) line column (%tab-width buffer)))

(define (blanks buffer from to)
  (check-buffer 'indentation:blanks buffer)
  (unless (and (fixnum? from) (fixnum? to) (fx<= 0 from))
    (assertion-violation 'indentation:blanks "not columns" from to))
  (%blanks buffer from to))

(define (relative-column buffer position)
  (check-buffer 'indentation:relative-column buffer)
  (check-position 'indentation:relative-column buffer position)
  (let* ([doc (buffers:document buffer)] [width (%tab-width buffer)] [goal (document:column doc position width)]
         [above (non-empty-line-above doc (document:line doc position))])
    (and above
         (let* ([at (document:column-position doc above goal width)]
                [at (if (and (fx> at (line-text-start doc above)) (fx> (document:column doc at width) goal)) (fx- at 1) at)]
                [word-end (if (blank? (document:token doc at))
                              at
                              (let loop ([p at]) (if (or (line-end? doc p) (blank? (document:token doc p))) p (loop (fx+ p 1)))))]
                [point (blanks-end doc word-end (document:length doc))])
           (and (not (line-end? doc point))
                (document:column doc point width))))))

(commands:define-command (guess-step [buffer (buffers:current)])
  "Sets indentation:step locally in BUFFER to the step the entry of its major mode in indentation:step-guessers reads from its text; leaves it when the mode has none or the entry finds none."
  (check-buffer 'indentation:guess-step buffer)
  (let ([guesser (let loop ([modes (modes:ancestry (modes:major-mode buffer))])
                   (cond
                     [(null? modes) #f]
                     [(tables:ref step-guessers (car modes) #f)]
                     [else (loop (cdr modes))]))])
    (when guesser
      (let ([guessed (guesser buffer)])
        (unless (or (not guessed) (and (fixnum? guessed) (fx> guessed 0)))
          (assertion-violation 'indentation:guess-step "the guesser returned neither a step nor #f" guesser guessed))
        (when guessed
          (buffers:with-buffer buffer (options:set-local! step guessed)))))))

(define (%guess-step-of buffer)
  (when (buffers:with-buffer buffer (guess-step?))
    (guess-step buffer)))

(hooks:add! modes:major-mode-changed %guess-step-of)

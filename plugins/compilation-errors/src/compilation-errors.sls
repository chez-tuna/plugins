#!tuna
(import (runs) (next-error) (search) (processes) (buffers) (document) (views) (layout) (files) (editing) (modes) (commands) (keys) (faces) (hooks) (options) (tables))

(define-enumeration severity (error warning info) %severities)

(define-record-type (%pattern %make-pattern pattern?)
  (sealed #t)
  (fields file line column severity query))

(define (%group? v) (and (fixnum? v) (fx> v 0)))

(define (%severity? v) (and (symbol? v) (enum-set-member? v (enum-set-universe (%severities)))))

(define (make-pattern regexp file line column severity)
  (unless (string? regexp)
    (assertion-violation 'compilation-errors:make-pattern "not a string" regexp))
  (unless (and (%group? file) (%group? line))
    (assertion-violation 'compilation-errors:make-pattern "not group numbers" file line))
  (unless (or (not column) (%group? column))
    (assertion-violation 'compilation-errors:make-pattern "neither a group number nor #f" column))
  (unless (or (%severity? severity)
              (and (pair? severity) (for-all (lambda (g) (or (not g) (%group? g))) (list (car severity) (cdr severity)))))
    (assertion-violation 'compilation-errors:make-pattern "neither a severity nor a pair of a warning group and an info group" severity))
  (%make-pattern file line column severity
    (search:make-query regexp search:regexp (search:case exact) (search:spaces literal))))

;; Two digits after the line number are ruled out, so a time stamp such
;; as 12:30:45 is no error, as Emacs's gnu rule does.
(define gnu
  (make-pattern
    (string-append
      "^(?:[[:alpha:]][[:alnum:].-]+: ?| +\\|?)?"
      "((?:[^0-9\\n\\t ]|[0-9]+[^0-9\\n])(?:[^\\n :]| [^/\\n-]|:[^ \\n])*?): ?"
      "([0-9]+)(?:-[0-9]+(?:\\.[0-9]+)?|[.:]([0-9]+)(?:-(?:[0-9]+\\.)?[0-9]+)?)?:"
      "(?: *(FutureWarning|RuntimeWarning|Warning|warning|W:)"
      "| *(Info|info|Information|information|Informational|informational|I:|instantiated from|required from|Note|note|\\[ skipping .+ \\])"
      "| *(?:Error|error)"
      "|[0-9]?(?:[^0-9\\n]|$)"
      "|[0-9][0-9][0-9])")
    1 2 3 (cons 4 5)))

(define gmake
  (make-pattern ": \\*\\*\\* \\[((.+?):([0-9]+): .+)\\]" 2 3 #f (severity info)))

(define gcc-include
  (make-pattern
    "^(?:In file included |                 |\\t)from ([0-9]*[^0-9\\n](?:[^\\n :]| [^-/\\n]|:[^ \\n])*?):([0-9]+)(?::([0-9]+))?(?:([:,]|$))?"
    1 2 3 (cons #f 4)))

(define rust
  (make-pattern
    "^(?:(error)|(warning)|(note))(?:\\[[A-Z0-9]+\\])?:[^\\n]*\\n +--> ([^\\n]+):([0-9]+):([0-9]+)"
    4 5 6 (cons 2 3)))

(define chez
  (make-pattern "^(?:(Warning)[^\\n]*?|[^\\n]*?)(?:at|near) line ([0-9]+), char ([0-9]+) of ([^\\n]+)$" 4 2 3 (cons 1 #f)))

(define python
  (make-pattern
    "^[ \\t]*File (\"?)([^,\" \\n\\t<>]+)\\1, lines? ([0-9]+)-?(?:[0-9]+)?(?:$|,(?: characters? ([0-9]+)-?(?:[0-9]+)?:)?([ \\n]Warning(?: [0-9]+)?:)?)"
    2 3 4 (cons 5 #f)))

(tables:define-table patterns
  "The patterns a build's output is read with, as Emacs's compilation-error-regexp-alist: keys made by compilation-errors:make-pattern, each with a real number, its order; lower orders are tried first, and the first to match a text takes it.")

(options:define-option skip-below (severity warning) %severity?
  "The least severity M-n, M-p, n, p and next-error stop at, as Emacs's compilation-skip-threshold: warning passes over infos, error over warnings too, info over nothing.")

(tables:define-table keymap "Keys in buffers in compilation-errors:mode.")

(tables:define-table error-keymap "Clicks on an error.")

(hooks:define-hook mode-hook
  "Called in each buffer that turns on compilation-errors:mode or a mode derived from it.")

(modes:define-major-mode mode (parent runs:mode) (lighter "Compilation") (keymap keymap) (hook mode-hook) (plugin-only #t))

(buffers:define-layer %error-layer (keymap error-keymap))

(buffers:define-layer %faces (priority 1))

(define-record-type %locus
  (sealed #t)
  (fields path line column severity))

(define-record-type %found
  (sealed #t)
  (fields start end file-start file-end locus))

(define %current-errors (make-weak-eq-hashtable))

(define (%errors-of b) (buffers:layer b %error-layer))

(define (%line-end doc line)
  (if (fx< line (document:line doc (fx- (document:length doc) 1)))
      (fx- (document:line-start doc (fx+ line 1)) 1)
      (fx- (document:length doc) 1)))

(define (%group-text b m n)
  (let-values ([(start end) (search:match-group m n)])
    (and start (buffers:text-between (buffers:document b) start end))))

(define (%severity-of b m severity)
  (cond
    [(symbol? severity) severity]
    [(and (car severity) (%group-text b m (car severity))) 'warning]
    [(and (cdr severity) (%group-text b m (cdr severity))) 'info]
    [else 'error]))

(define (%severity-face s)
  (case s [(error) faces:error] [(warning) faces:warning] [else faces:success]))

(define (%folder b)
  (let ([d (processes:options-directory (runs:options b))])
    (if (char=? (string-ref d (fx- (string-length d) 1)) #\/) d (string-append d "/"))))

(define (%claimed? found start end)
  (exists (lambda (f) (and (fx< (%found-start f) end) (fx< start (%found-end f)))) found))

(define (%ordered-patterns)
  (map car
    (list-sort (lambda (x y) (< (cdr x) (cdr y)))
      (map (lambda (entry)
             (unless (real? (cdr entry))
               (assertion-violation 'compilation-errors:patterns "not a real number" (cdr entry)))
             entry)
           (tables:entries patterns)))))

(define (%matches b from to)
  (let ([folder (%folder b)])
    (fold-left
      (lambda (found p)
        (let loop ([at from] [found found])
          (let ([m (and (fx< at to) (search:find b (%pattern-query p) at (search:direction forward) from to 0 to))])
            (if (not m)
                found
                (let ([start (search:match-start m)] [end (search:match-end m)])
                  (loop (if (fx> end start) end (fx+ start 1))
                        (if (or (fx= end start) (%claimed? found start end))
                            found
                            (let-values ([(file-start file-end) (search:match-group m (%pattern-file p))])
                              (let ([column (and (%pattern-column p) (%group-text b m (%pattern-column p)))])
                                (cons (make-%found start end file-start file-end
                                            (make-%locus (files:expanded-path (%group-text b m (%pattern-file p)) folder)
                                                         (string->number (%group-text b m (%pattern-line p)))
                                                         (and column (fxmax 0 (fx- (string->number column) 1)))
                                                         (%severity-of b m (%pattern-severity p))))
                                      found))))))))))
      '() (%ordered-patterns))))

(define (%parse! b from to)
  (let* ([doc (buffers:document b)] [start (document:line-start doc (document:line doc from))]
         [found (list-sort (lambda (x y) (fx< (%found-start x) (%found-start y))) (%matches b start to))])
    (buffers:set-spans! (%errors-of b) start to
      (map (lambda (f) (list (%found-start f) (%found-end f) (list (cons 'compilation-errors-locus (%found-locus f))))) found))
    (buffers:set-spans! (buffers:layer b %faces) start to
      (map (lambda (f) (list (%found-file-start f) (%found-file-end f)
                             (list (cons 'face (%severity-face (%locus-severity (%found-locus f)))))))
           found))))

(define (%in-mode? b) (modes:derived? (modes:major-mode b) mode))

(define (%output-written b from to)
  (when (%in-mode? b) (%parse! b from to)))

(define (%span-locus span) (cdr (assq 'compilation-errors-locus (caddr span))))

(define (%errors b) (buffers:spans (%errors-of b) 0 (document:length (buffers:document b))))

(define (%rank severity) (case severity [(error) 2] [(warning) 1] [else 0]))

(define (%stops b)
  (let ([least (%rank (buffers:with-buffer b (skip-below)))])
    (filter (lambda (s) (fx>= (%rank (%locus-severity (%span-locus s))) least)) (%errors b))))

(define (%containing spans p)
  (find (lambda (s) (and (fx<= (car s) p) (fx< p (cadr s)))) spans))

(define (%error-at b p)
  (let* ([doc (buffers:document b)] [line (document:line doc p)] [start (document:line-start doc line)]
         [spans (buffers:spans (%errors-of b) start (fxmax (fx+ start 1) (%line-end doc line)))])
    (or (%containing spans p) (and (pair? spans) (car spans)))))

(define %before-first -1)

(define (%nth-error b p n)
  (let* ([inside (and (not (fx= p %before-first)) (%containing (%errors b) p))]
         [from (if inside (car inside) p)])
    (if (fx> n 0)
        (let ([after (filter (lambda (s) (fx> (car s) from)) (%stops b))])
          (and (fx>= (length after) n) (list-ref after (fx- n 1))))
        (let ([before (reverse (filter (lambda (s) (fx< (car s) from)) (%stops b)))])
          (and (fx>= (length before) (fx- 0 n)) (list-ref before (fx- (fx- 0 n) 1)))))))

(define (%no-more who b n)
  (error who
    (cond
      [(fx< n 0) "Moved back before first error"]
      [(and (runs:run-buffer? b) (not (runs:status b))) "No more errors yet"]
      [else "Past last error"])))

(define (%current-position b)
  (let ([a (eq-hashtable-ref %current-errors b #f)])
    (if a (buffers:anchor-position a) %before-first)))

(define (%go! who view span go)
  (let* ([b (views:buffer view)] [locus (%span-locus span)] [path (%locus-path locus)])
    (eq-hashtable-set! %current-errors b (buffers:anchor b (car span)))
    (unless (file-exists? path)
      (error who (format "~a does not exist" (files:abbreviated-path path))))
    (let* ([target (files:visit path)]
           [at (editing:line-position target (%locus-line locus) (or (%locus-column locus) 0))]
           [doc (buffers:document target)])
      (go b target at (list (list at (fxmax at (%line-end doc (document:line doc at)))))))))

(define (%move who view n)
  (let* ([b (views:buffer view)] [span (%nth-error b (views:point view) n)])
    (unless span (%no-more who b n))
    (views:set-point! view (car span))
    span))

(define (%step who view n from go)
  (let* ([b (views:buffer view)]
         [p (if (eq? from (next-error:from start)) %before-first (%current-position b))]
         [span (if (fx= n 0)
                   (or (and (not (fx= p %before-first)) (%error-at b p)) (%error-at b (views:point view)) (error who "No error here"))
                   (or (%nth-error b p n) (%no-more who b n)))])
    (views:set-point! view (car span))
    (%go! who view span go)))

(define (next-error-function view n from)
  (%step 'compilation-errors:next-error-function view n from next-error:visit-locus))

(define (%here who view)
  (or (%error-at (views:buffer view) (views:point view)) (error who "No error here")))

(commands:define-command (goto-error)
  "Visits the source of the error at point in another view, and selects it."
  (let ([view (views:current)])
    (%go! 'compilation-errors:goto-error view (%here 'compilation-errors:goto-error view) next-error:visit-locus)
    (next-error:tell-locus (views:buffer view) 0)))

(commands:define-command (mouse-goto-error [event (keys:command-event)])
  "As compilation-errors:goto-error, for the error clicked, after selecting its view."
  (unless (keys:event? event)
    (assertion-violation 'compilation-errors:mouse-goto-error "not a mouse event" event))
  (let* ([posn (keys:event-end event)] [view (views:posn-view posn)] [p (views:posn-point posn)])
    (unless (and view p)
      (error 'compilation-errors:mouse-goto-error "No error here"))
    (layout:select! view)
    (views:set-point! view p)
    (goto-error)))

(commands:define-command (display-error)
  "Shows the source of the error at point in another view, highlighted, and keeps this view selected."
  (let ([view (views:current)])
    (%go! 'compilation-errors:display-error view (%here 'compilation-errors:display-error view) next-error:show-locus)))

(commands:define-command (next-error [n (commands:prefix-number)])
  "Moves point to the start of the Nth next error, without visiting it; backward for a negative N."
  (%move 'compilation-errors:next-error (views:current) n))

(commands:define-command (previous-error [n (commands:prefix-number)])
  "Moves point to the start of the Nth previous error, without visiting it."
  (%move 'compilation-errors:previous-error (views:current) (- n)))

(define (%show! who n)
  (let ([view (views:current)])
    (%step who view n (next-error:from point) next-error:show-locus)
    (next-error:tell-locus (views:buffer view) n)))

(commands:define-command (show-next-error [n (commands:prefix-number)])
  "Moves to the Nth error after the current one and shows its source in another view, highlighted; this view stays selected."
  (%show! 'compilation-errors:show-next-error n))

(commands:define-command (show-previous-error [n (commands:prefix-number)])
  "As compilation-errors:show-next-error, backward."
  (%show! 'compilation-errors:show-previous-error (- n)))

(define (%set-local-options) (options:set-local! next-error:function next-error-function))

(define (%started b)
  (when (%in-mode? b)
    (eq-hashtable-delete! %current-errors b)
    (next-error:select-buffer b)))

(tables:set! patterns python 20)
(tables:set! patterns chez 30)
(tables:set! patterns gmake 40)
(tables:set! patterns gcc-include 50)
(tables:set! patterns rust 60)
(tables:set! patterns gnu 90)
(hooks:add! mode-hook %set-local-options)
(hooks:add! runs:started %started)
(hooks:add! runs:output-written %output-written)
(keys:bind! keymap "RET" goto-error)
(keys:bind! keymap "C-c C-c" goto-error)
(keys:bind! keymap "C-o" display-error)
(keys:bind! keymap "M-n" next-error)
(keys:bind! keymap "M-p" previous-error)
(keys:bind! keymap "TAB" next-error)
(keys:bind! keymap "<backtab>" previous-error)
(keys:bind! keymap "n" show-next-error)
(keys:bind! keymap "p" show-previous-error)
(keys:bind! error-keymap "<mouse-1>" mouse-goto-error)
(keys:bind! error-keymap "<mouse-2>" mouse-goto-error)

#!tuna
(import (only (files disk) new-line) (git) (git-mode) (git-diff) (git-log) (git-file) (transient) (buffers) (document) (views) (layout) (keys) (commands)
        (modes) (files) (editing) (ask) (kill-ring) (jobs) (timers) (hooks) (options) (tables) (web) (haml))
;; The command git-blame:reverse takes Scheme's name.
(import (rename (only (chezscheme) reverse) (reverse list-reverse)))

(define %self (current-owner))

(define-enumeration %style-part-name (heading highlight separator message margin) style-part)

(define-record-type (%style %make-style style?)
  (sealed #t)
  (fields parts))

(define (style parts)
  (unless (and (enum-set? parts) (enum-set-subset? parts (enum-set-universe (style-part))))
    (assertion-violation 'git-blame:style "not a set of style parts" parts))
  (%make-style parts))

(define (%has? s part) (enum-set-member? part (%style-parts s)))

(define headings-style (style (style-part heading)))
(define highlight-style (style (style-part highlight)))
(define lines-style (style (style-part separator message)))
(define margin-style (style (style-part margin)))

(define (%styles? v) (and (list? v) (pair? v) (for-all style? v)))

(options:define-option styles (list headings-style highlight-style lines-style margin-style) %styles?
  "The styles git-blame:cycle-style goes through; a blame starts with the first.")

(options:define-option echo-style lines-style style?
  "The style git-blame:echo blames in.")

(options:define-option read-only? #t boolean?
  "Whether blaming makes the buffer read-only, as Magit's magit-blame-read-only.")

(options:define-option arguments '("-w") (lambda (v) (and (list? v) (for-all string? v)))
  "The arguments the blame menu starts with.")

(options:define-option line-mode #f boolean?
  "Whether the selected view shows the blame of its primary cursor's line after the line's end."
  (lambda (v) (%follow-line-mode!)))

(options:define-option line-delay 0 (lambda (v) (and (real? v) (>= v 0)))
  "Seconds point rests on a line before its blame shows, as Zed's inline_blame.delay_ms.")

(hooks:define-hook mode-hook
  "Called in a buffer when blaming starts there, for entries that turn off what blaming conflicts with, as Magit's magit-blame-disable-modes.")

(hooks:define-hook chunk-entered
  "Called with a blamed buffer and its chunk at point when point enters another chunk, after the command that moved it.")

(tables:define-table keymap "Keys while a buffer is blamed.")

(tables:define-table read-only-keymap "Keys while a buffer is blamed and read-only.")

;; A chunk's lines are anchored, so its heading stays with them while the
;; buffer is edited before the next blame. Its name is the commit it
;; shows, which for a removal is the one that removed its lines.
(define-record-type (%chunk %make-chunk chunk?)
  (sealed #t)
  (fields start end blamed name commit))

(define-record-type %state
  (sealed #t)
  (fields type arguments (mutable style) was-read-only recursive? (mutable chunks) (mutable done?) (mutable task)
          (mutable last-chunk)))

(define %states (make-weak-eq-hashtable))

(define (%state-of b) (eq-hashtable-ref %states b #f))

(modes:define-minor-mode blaming?
  "Whether the buffer is blamed."
  (state args (let ([b (if (null? args) (buffers:current) (car args))]) (and (buffers:buffer? b) (%state-of b) #t)))
  (lighter "Blame")
  (keymap keymap))

(modes:define-minor-mode read-only-mode?
  "Whether the buffer is blamed and read-only, so blame's single keys are on."
  (state args (let ([b (if (null? args) (buffers:current) (car args))])
                (and (buffers:buffer? b) (%state-of b) (buffers:read-only? b) #t)))
  ;; Ahead of a blob's keys, as Magit puts its blame keys before others,
  ;; so q quits blaming before it buries the blob.
  (depth -10)
  (keymap read-only-keymap))

(define uncommitted-heading "Not Yet Committed")

(define (%pad s n) (if (fx< (string-length s) n) (string-append s (make-string (fx- n (string-length s)) #\space)) s))

(define (%uncommitted? chunk) (string=? (git:blame-chunk-commit chunk) git:zero-commit))

(define (%chunk-uncommitted? c) (string=? (%chunk-name c) git:zero-commit))

(define (heading-text chunk commit)
  (if (or (%uncommitted? chunk) (not commit))
      uncommitted-heading
      (string-append (%pad (git:blame-commit-author commit) 20) " " (git-mode:date (git:blame-commit-committer-time commit)) " "
                     (git:blame-commit-summary commit))))

(define (margin-text chunk commit index)
  (cond
    [(or (%uncommitted? chunk) (not commit)) (if (fx= index 0) uncommitted-heading "")]
    [(fx= index 0) (git:blame-commit-summary commit)]
    [(fx= index 1) (string-append (substring (git-mode:date (git:blame-commit-committer-time commit)) 0 10) " "
                                  (git:blame-commit-author commit))]
    [(fx= index 2) (git:blame-chunk-commit chunk)]
    [else ""]))

(define (line-text chunk commit)
  (if (or (not chunk) (%uncommitted? chunk) (not commit))
      "Not Committed Yet"
      (string-append (git:blame-commit-author commit) ", " (git-mode:age (git:blame-commit-author-time commit) #f) " ago • "
                     (git:blame-commit-summary commit))))

(jobs:define-worker (%encoder input emit)
  (import (files disk))
  (emit (encode-document (vector-ref input 0) (vector-ref input 1))))

(jobs:define-worker (%mapper input emit)
  (import (files disk))
  (emit (line-hunks (vector-ref input 1) (let-values ([(doc format) (decode-bytes (vector-ref input 0) (vector-ref input 2))]) doc))))

(define (%call worker input) (call-as-owner %self (lambda () (jobs:call worker input))))

(jobs:define-worker (%version-mapper input emit)
  (import (files disk))
  (emit (let ([decoded (lambda (bytes) (let-values ([(doc format) (decode-bytes bytes (vector-ref input 2))]) doc))])
          (line-hunks (decoded (vector-ref input 0)) (decoded (vector-ref input 1))))))

(define (%file-of b)
  (let ([revision (buffers:with-buffer b (git-file:revision))])
    (if revision
        (values (buffers:with-buffer b (git-mode:repository)) revision (buffers:with-buffer b (git-file:path)))
        (let* ([p (files:path b)] [repository (and p (git:find-repository (path-parent p)))])
          (values repository #f (and repository (substring p (string-length (git:repository-root repository)) (string-length p))))))))

(define (%repository-of b) (let-values ([(repository revision file) (%file-of b)]) repository))

;; A version of the file is decoded as the buffer was, so lines of a
;; buffer read literally map byte for byte.
(define (%text-format-of b)
  (if (buffers:with-buffer b (git-file:revision)) (buffers:with-buffer b (git-file:text-format)) (files:text-format b)))

;; Adjacent chunks of one commit are one, as Magit's
;; magit-blame--make-overlays joins them. A removal's chunk shows the
;; commit after the one git blames, which removed its lines, as Magit's
;; magit-blame--parse-chunk swaps them.
(define (%chunks b blame repository removal?)
  (let ([doc (buffers:document b)] [details (make-hashtable string-hash string=?)])
    (define (shown c)
      (let ([previous (and removal? (git:blame-chunk-previous-commit c))])
        (if previous
            (values previous (or (hashtable-ref details previous #f)
                                 (let ([d (git:blame-commit-at repository previous)]) (hashtable-set! details previous d) d)))
            (values (git:blame-chunk-commit c) (git:blame-commit-of blame c)))))
    (define (start-of line)
      (if (fx> line (document:line doc (document:length doc)))
          (fx- (document:length doc) 1)
          (fxmax 1 (document:line-start doc line))))
    (let loop ([chunks (git:blame-chunks blame)] [acc '()])
      (if (null? chunks)
          (list-reverse acc)
          (let*-values ([(c) (car chunks)] [(name commit) (shown c)]
                        [(end) (buffers:anchor-after b (start-of (+ (git:blame-chunk-final-line c) (git:blame-chunk-count c))))])
            (if (and (pair? acc) (string=? (%chunk-name (car acc)) name))
                (loop (cdr chunks) (cons (%make-chunk (%chunk-start (car acc)) end (%chunk-blamed (car acc)) name (%chunk-commit (car acc)))
                                         (cdr acc)))
                (loop (cdr chunks)
                      (cons (%make-chunk (buffers:anchor b (start-of (git:blame-chunk-final-line c))) end c name commit) acc))))))))

(define (%blame! b)
  (let ([st (%state-of b)])
    (let-values ([(repository revision file) (%file-of b)])
      (ask:message "Blaming...")
      (%state-done?-set! st #f)
      (let ([blame (guard (c [(git:failed-condition? c)
                              (when (eq? st (%state-of b)) (%stop! b))
                              (ask:message "Blaming...failed")
                              #f])
                     (git:blame repository file
                                (append (if (memq (%state-type st) '(removal reverse)) '("--reverse") '()) (%state-arguments st))
                                (cond
                                  [(and revision (not (string=? revision "{index}"))) revision]
                                  [else (%call %encoder (vector (buffers:document b) (%text-format-of b)))])))])
        (when (and blame (buffers:live? b) (eq? st (%state-of b)))
          (%state-chunks-set! st (%chunks b blame repository (eq? (%state-type st) 'removal)))
          (%state-done?-set! st #t)
          (%draw! b)
          (ask:message "Blaming...done"))))))

(define (%start! b type arguments the-style recursive?)
  (let ([st (make-%state type arguments the-style (buffers:read-only? b) recursive? '() #f #f #f)])
    (eq-hashtable-set! %states b st)
    (when (and (read-only?) (not (eq? the-style (echo-style))))
      (buffers:set-read-only! b #t))
    (buffers:with-buffer b (mode-hook))
    (%blame! b)))

(define (%stop! b)
  (let ([st (%state-of b)])
    (when st
      (eq-hashtable-delete! %states b)
      (when (buffers:live? b)
        (buffers:set-read-only! b (%state-was-read-only st))
        (%draw! b)))))

(define (%draw-heading node view)
  (haml (:div.git-blame-heading (document:node-attribute node 'text ""))))

(buffers:define-kind %heading (content atom) (draw %draw-heading))

(define (%draw-separator node view) (haml (:div.git-blame-separator)))

(buffers:define-kind %separator (content atom) (draw %draw-separator))

(buffers:define-layer %headings)

(define (%line-end doc p)
  (let ([line (document:line doc p)])
    (if (fx< line (document:line doc (document:length doc)))
        (fx- (document:line-start doc (fx+ line 1)) 1)
        (fx- (document:length doc) 1))))

(define (%draw! b)
  (let ([st (%state-of b)] [doc (buffers:document b)])
    (buffers:set-spans! (buffers:layer b %headings) 0 (document:length doc)
      (if (not st)
          '()
          (let ([s (%state-style st)])
            (fold-right
              (lambda (c acc)
                (let ([start (buffers:anchor-position (%chunk-start c))])
                  (append
                    (if (%has? s 'heading)
                        (list (list start start (list (cons 'before (%heading (list (cons 'text (heading-text (%chunk-blamed c) (%chunk-commit c)))))))))
                        '())
                    (if (%has? s 'separator) (list (list start start (list (cons 'before (%separator '()))))) '())
                    (if (%has? s 'highlight) (list (list start (%line-end doc start) (list (cons 'face 'git-blame.highlight)))) '())
                    acc)))
              '() (%state-chunks st)))))))

(define (%margin view client start end)
  (let* ([b (views:buffer view)] [st (and b (%state-of b))])
    (and st (%has? (%state-style st) 'margin)
         (let ([doc (buffers:document b)])
           (fold-right
             (lambda (c acc)
               (let* ([s (buffers:anchor-position (%chunk-start c))] [e (buffers:anchor-position (%chunk-end c))]
                      [first (document:line doc s)] [last (if (fx< s e) (document:line doc (fx- e 1)) first)])
                 (if (or (fx< e start) (fx> s end))
                     acc
                     (let loop ([line last] [acc acc])
                       (if (fx< line first)
                           acc
                           (loop (fx- line 1)
                                 (cons (list (document:line-start doc line)
                                             (margin-text (%chunk-blamed c) (%chunk-commit c) (fx- line first)))
                                       acc)))))))
             '() (%state-chunks st))))))

(define (%chunk-at st p)
  (find (lambda (c) (fx<= (buffers:anchor-position (%chunk-start c)) p (fx- (buffers:anchor-position (%chunk-end c)) 1)))
        (%state-chunks st)))

(define (%blamed-view who)
  (let* ([v (views:current)] [b (and v (views:buffer v))] [st (and b (%state-of b))])
    (unless st (error who "Not blaming"))
    (values v b st)))

;; Point's line is the chunk's line in the chunk's own commit, as Magit's
;; orig-line gives it, then the line of the previous version that
;; corresponds, by a line diff of the two, which Magit leaves to do.
(define (%previous-line repository c line first format)
  (let* ([blamed (%chunk-blamed c)]
         [own (+ (git:blame-chunk-original-line blamed) (- line first))]
         [mine (git:working-text repository (%chunk-name c) (git:blame-chunk-path blamed))]
         [before (git:working-text repository (git:blame-chunk-previous-commit blamed) (git:blame-chunk-previous-path blamed))])
    (and mine before
         (let-values ([(line inside?) (new-line (%call %version-mapper (vector mine before format)) (- own 1))]) (+ line 1)))))

;; As Magit's magit-blame--pre-blame-assert and -setup: blaming again
;; with the same type blames the chunk's previous version.
(define (%blame-command! who type arguments)
  (let* ([b (buffers:current)] [v (views:current)] [st (%state-of b)])
    (let-values ([(repository revision file) (%file-of b)])
      (unless repository (git-mode:current-repository))
      (cond
        [(and st (eq? (%state-type st) type))
         (let ([c (and v (%chunk-at st (views:point v)))])
           (unless (%state-done? st)
             (unless c (error who "Still blaming, commit data not available yet")))
           (let ([previous (and c (git:blame-chunk-previous-commit (%chunk-blamed c)))])
             (unless previous (error who "Chunk has no further history"))
             (let* ([line (and (not (%chunk-uncommitted? c)) (%previous-line repository c (document:line (buffers:document b) (views:point v))
                                                                                 (document:line (buffers:document b) (buffers:anchor-position (%chunk-start c)))
                                                                                 (%text-format-of b)))]
                    [blob (git-file:visit-blob repository previous (git:blame-chunk-previous-path (%chunk-blamed c)))])
               (when line
                 (let ([doc (buffers:document blob)])
                   (views:set-point! (layout:selected-view) (fxmax 1 (document:line-start doc (fxmin line (document:line doc (document:length doc))))))))
               (unless (%state-of blob)
                 (%start! blob type (%state-arguments st) (%state-style st) #t)))))]
        [else
         (unless (or revision file) (error who "Buffer isn't visiting a file"))
         (unless (or revision (git:index-entry repository file)) (error who "Buffer isn't visiting a tracked file"))
         (when st (%stop! b))
         (%start! b type arguments (car (styles)) #f)]))))

(commands:define-command (addition [arguments (transient:arguments menu)])
  "Blames the buffer for the commits that added each line; while blaming so, blames the chunk's previous version."
  (%blame-command! 'git-blame:addition 'addition arguments))

(define (%reverse! who type arguments)
  (unless (buffers:with-buffer (buffers:current) (git-file:revision))
    (error who "Only blob buffers can be blamed in reverse"))
  (%blame-command! who type arguments))

(commands:define-command (removal [arguments (transient:arguments menu)])
  "Blames a blob for the commits that removed each line, up to HEAD."
  (%reverse! 'git-blame:removal 'removal arguments))

(commands:define-command (reverse [arguments (transient:arguments menu)])
  "Blames a blob for the last commits each line still exists in, up to HEAD."
  (%reverse! 'git-blame:reverse 'reverse arguments))

(commands:define-command (echo [arguments (transient:arguments menu)])
  "Blames a file buffer in git-blame:echo-style, leaving it editable, each chunk's summary echoed as point enters it."
  (let ([b (buffers:current)])
    (when (buffers:with-buffer b (git-file:revision)) (error 'git-blame:echo "Blob buffers aren't supported"))
    (let ([st (%state-of b)])
      (if st
          (begin
            (%state-style-set! st (echo-style))
            (buffers:set-read-only! b (%state-was-read-only st))
            (%draw! b))
          (let-values ([(repository revision file) (%file-of b)])
            (unless file (error 'git-blame:echo "Buffer isn't visiting a file"))
            (unless (git:index-entry repository file) (error 'git-blame:echo "Buffer isn't visiting a tracked file"))
            (eq-hashtable-set! %states b (make-%state 'addition arguments (echo-style) (buffers:read-only? b) #f '() #f #f #f))
            (buffers:with-buffer b (mode-hook))
            (%blame! b))))))

(commands:define-command (quit)
  "Turns blaming off, read-only back to what it was, and kills a recursive blame's version."
  (let-values ([(v b st) (%blamed-view 'git-blame:quit)])
    (%stop! b)
    (when (%state-recursive? st) (buffers:kill! b))))

(define (%move! who forward?)
  (let-values ([(v b st) (%blamed-view who)])
    (let* ([p (views:point v)] [starts (map (lambda (c) (buffers:anchor-position (%chunk-start c))) (%state-chunks st))]
           [target (if forward?
                       (find (lambda (s) (fx> s p)) starts)
                       (let ([before (filter (lambda (s) (fx< s p)) starts)])
                         (and (pair? before) (car (last-pair before)))))])
      (unless target (error who "No more chunks"))
      (views:set-point! v target))))

(commands:define-command (next-chunk) "Moves to the next chunk's first line." (%move! 'git-blame:next-chunk #t))

(commands:define-command (previous-chunk) "Moves to the previous chunk's first line." (%move! 'git-blame:previous-chunk #f))

(define (%move-same! who forward?)
  (let-values ([(v b st) (%blamed-view who)])
    (let ([here (%chunk-at st (views:point v))])
      (unless here (error who "This chunk hasn't been blamed yet"))
      (let* ([commit (%chunk-name here)]
             [same (filter (lambda (c) (string=? commit (%chunk-name c))) (%state-chunks st))]
             [s (buffers:anchor-position (%chunk-start here))]
             [target (if forward?
                         (find (lambda (c) (fx> (buffers:anchor-position (%chunk-start c)) s)) same)
                         (let ([before (filter (lambda (c) (fx< (buffers:anchor-position (%chunk-start c)) s)) same)])
                           (and (pair? before) (car (last-pair before)))))])
        (unless target (error who "No more chunks from same commit"))
        (views:set-point! v (buffers:anchor-position (%chunk-start target)))))))

(commands:define-command (next-chunk-same-commit) "Moves to the next chunk of the same commit." (%move-same! 'git-blame:next-chunk-same-commit #t))

(commands:define-command (previous-chunk-same-commit)
  "Moves to the previous chunk of the same commit."
  (%move-same! 'git-blame:previous-chunk-same-commit #f))

(define (%commit-at who)
  (let-values ([(v b st) (%blamed-view who)])
    (let ([c (%chunk-at st (views:point v))])
      (unless c (error who "This chunk hasn't been blamed yet"))
      (when (%chunk-uncommitted? c) (error who "This line has not been committed yet"))
      (values b c))))

(commands:define-command (show-commit)
  "Shows the chunk's commit in the commit buffer, selected."
  (let-values ([(b c) (%commit-at 'git-blame:show-commit)])
    (let ([d (git-diff:show-revision (%repository-of b) (%chunk-name c) (git:diff-arguments))])
      (layout:select! (layout:display-buffer d)))))

(define (%show-or-scroll! who scroll)
  (let-values ([(b c) (%commit-at who)])
    (git-diff:show-or-scroll-revision! (%repository-of b) (%chunk-name c) scroll)))

(commands:define-command (show-or-scroll-up)
  "Shows the chunk's commit without selecting it; when shown, scrolls it up."
  (%show-or-scroll! 'git-blame:show-or-scroll-up views:scroll-forward!))

(commands:define-command (show-or-scroll-down)
  "Shows the chunk's commit without selecting it; when shown, scrolls it down."
  (%show-or-scroll! 'git-blame:show-or-scroll-down views:scroll-backward!))

(commands:define-command (copy-hash)
  "With an active region, copies it; else puts the chunk's full hash on the kill ring and echoes it."
  (let ([v (views:current)])
    (if (and v (views:mark v) (not (= (views:mark v) (views:point v))))
        (editing:kill-ring-save)
        (let-values ([(b c) (%commit-at 'git-blame:copy-hash)])
          (let ([hash (%chunk-name c)])
            (kill-ring:push! (list hash))
            (ask:message hash))))))

(commands:define-command (cycle-style)
  "Draws the next style of git-blame:styles."
  (let-values ([(v b st) (%blamed-view 'git-blame:cycle-style)])
    (let ([next (let ([rest (memq (%state-style st) (styles))]) (if (and rest (pair? (cdr rest))) (cadr rest) (car (styles))))])
      (%state-style-set! st next)
      (%draw! b))))

(define (%entered command)
  (let* ([v (views:current)] [b (and v (views:buffer v))] [st (and b (%state-of b))])
    (when (and st (%state-done? st))
      (let ([c (%chunk-at st (views:point v))])
        (unless (eq? c (%state-last-chunk st))
          (%state-last-chunk-set! st c)
          (when c (chunk-entered b c)))))))

(define (%echo-summary b c)
  (let ([st (%state-of b)])
    (when (and st (%has? (%state-style st) 'message))
      (ask:message (if (%chunk-commit c) (git:blame-commit-summary (%chunk-commit c)) "Commit data not available yet.  Still blaming.")))))

;; As Magit's magit-blame-maybe-update-revision-buffer: a commit buffer
;; already shown follows the chunk, after the delay a log's preview has.
(define %preview #f)

(define (%follow-in-commit-buffer b c)
  (let* ([repository (%repository-of b)]
         [shown (and repository (git-mode:unlocked-buffer repository git-diff:revision-mode))])
    (when (and shown (pair? (views:showing shown)) (not (%chunk-uncommitted? c)))
      (when %preview (timers:cancel! %preview))
      (set! %preview
        (timers:run-after (git-log:preview-delay)
          (lambda ()
            (set! %preview #f)
            (let ([st (%state-of b)])
              (when (and st (eq? c (%state-last-chunk st)) (buffers:live? shown))
                (git-diff:show-revision repository (%chunk-name c) (git:diff-arguments))))))))))

;; As VS Code's: one blame of the committed text, read again after each git
;; command, and the buffer's lines mapped to it by a line diff, run again
;; after each edit, so no git runs while typing.
(define-record-type %line-state
  (sealed #t)
  (fields repository file (mutable tracked?) (mutable head) (mutable blame) (mutable committed) (mutable hunks) (mutable version)
          (mutable busy?) (mutable again?)))

(define %line-states (make-weak-eq-hashtable))

(define (%line-mode-in? b)
  (and (buffers:live? b) (buffers:with-buffer b (line-mode)) (files:path b) (not (%state-of b))
       (not (buffers:with-buffer b (git-file:revision)))))

(define (%line-state-of b)
  (or (eq-hashtable-ref %line-states b #f)
      (let-values ([(repository revision file) (%file-of b)])
        (and repository file
             (let ([st (make-%line-state repository file #f #f #f #f '() #f #f #f)])
               (eq-hashtable-set! %line-states b st)
               st)))))

(define (%map-lines! b)
  (let ([st (%line-state-of b)])
    (when st
      (if (%line-state-busy? st)
          (%line-state-again?-set! st #t)
          (begin
            (%line-state-busy?-set! st #t)
            (%line-state-again?-set! st #f)
            (call-as-owner %self
              (lambda ()
                (spawn-task
                  (lambda (restore)
                    (let loop ()
                      (guard (c [(not (cancelled? c)) (report c)])
                        (unless (%line-state-committed st)
                          (%line-state-tracked?-set! st (and (git:index-entry (%line-state-repository st) (%line-state-file st)) #t))
                          (%line-state-head-set! st (git:resolve-commit (%line-state-repository st) "HEAD"))
                          (let ([committed (git:working-text (%line-state-repository st) "HEAD" (%line-state-file st))])
                            (%line-state-committed-set! st (or committed (make-bytevector 0)))
                            (%line-state-blame-set! st (and committed (git:blame (%line-state-repository st) (%line-state-file st) '() "HEAD")))))
                        (let* ([version (buffers:version b)]
                               [hunks (%call %mapper (vector (%line-state-committed st) (buffers:document b) (%text-format-of b)))])
                          (%line-state-hunks-set! st hunks)
                          (%line-state-version-set! st version)))
                      (if (and (%line-state-again? st) (buffers:live? b))
                          (begin (%line-state-again?-set! st #f) (loop))
                          (%line-state-busy?-set! st #f))))))))))))

(define (%line-chunk st line)
  (let-values ([(committed inside?) (new-line (%line-state-hunks st) line)])
    (let ([committed (and (not inside?) committed)] [blame (%line-state-blame st)])
    (and committed blame
         (find (lambda (c) (<= (git:blame-chunk-final-line c) (+ committed 1) (+ (git:blame-chunk-final-line c) (git:blame-chunk-count c) -1)))
               (git:blame-chunks blame))))))

(define (%draw-line-blame node view)
  (haml (:span.git-blame-line (document:node-attribute node 'text ""))))

(buffers:define-kind %line-blame (content atom) (draw %draw-line-blame))

(define %rested #f)

(define (%line-blames view client start end)
  (let ([b (views:buffer view)])
    (if (and b (eq? view (layout:selected-view)) (%line-mode-in? b))
        (let ([st (eq-hashtable-ref %line-states b #f)] [doc (buffers:document b)] [p (views:point view)])
          (if (and st (%line-state-tracked? st) (eqv? (%line-state-version st) (buffers:version b))
                   (equal? %rested (cons view (document:line doc p))))
              (let* ([line (fx- (document:line doc p) 1)] [chunk (%line-chunk st line)]
                     [end-of-line (%line-end doc p)])
                (if (fx<= start end-of-line end)
                    (list (list end-of-line end-of-line
                                (list (cons 'after (%line-blame (list (cons 'text (line-text chunk (and chunk (git:blame-commit-of (%line-state-blame st) chunk))))))))))
                    '()))
              '()))
        '())))

(define %rest-timer #f)

(define (%moved command)
  (let* ([v (layout:selected-view)] [b (and v (views:buffer v))])
    (when (and b (%line-mode-in? b))
      (let ([here (cons v (document:line (buffers:document b) (views:point v)))])
        (unless (equal? here %rested)
          (when %rest-timer (timers:cancel! %rest-timer) (set! %rest-timer #f))
          (if (> (line-delay) 0)
              (begin
                (set! %rested #f)
                (set! %rest-timer (timers:run-after (line-delay) (lambda () (set! %rest-timer #f) (set! %rested here)))))
              (set! %rested here))))
      (let ([st (%line-state-of b)])
        (when (and st (not (eqv? (%line-state-version st) (buffers:version b))))
          (%map-lines! b))))))

(define %line-edited (make-weak-eq-hashtable))

(define (%edited b edit)
  (when (eq-hashtable-contains? %line-states b)
    (eq-hashtable-set! %line-edited b #t)))

(define (%map-edited ended)
  (let ([bs (vector->list (hashtable-keys %line-edited))])
    (hashtable-clear! %line-edited)
    (for-each (lambda (b) (when (%line-mode-in? b) (%map-lines! b))) bs))
  (ended))

;; As VS Code's: the committed text is blamed again only when HEAD moved;
;; a command that only stages, which may track a file, reads that alone.
(define (%command-ended repository command)
  (let ([followed (filter (lambda (b)
                            (let ([st (eq-hashtable-ref %line-states b #f)])
                              (and st (string=? (git:repository-root (%line-state-repository st)) (git:repository-root repository)))))
                          (vector->list (hashtable-keys %line-states)))])
    (when (pair? followed)
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (let ([head (git:resolve-commit repository "HEAD")])
                (for-each
                  (lambda (b)
                    (let ([st (eq-hashtable-ref %line-states b #f)])
                      (when st
                        (if (equal? head (%line-state-head st))
                            (%line-state-tracked?-set! st (and (git:index-entry repository (%line-state-file st)) #t))
                            (begin
                              (eq-hashtable-delete! %line-states b)
                              (when (%line-mode-in? b) (%map-lines! b)))))))
                  followed)))))))))

(define (%follow-line-mode!)
  (let* ([v (layout:selected-view)] [b (and v (views:buffer v))])
    (when (and b (%line-mode-in? b)) (%moved #f))))

(transient:define-menu menu "Blaming." (title "Blame") (arguments arguments))

(commands:define-command (show-menu) "Shows the blame menu." (transient:show! menu))

;; As Transient's transient-read-number-N+: a positive whole number, or
;; nothing for the switch alone.
(define (%number-reader question)
  (let ([answer (ask:line question)])
    (if (or (string=? answer "")
            (and (char<=? #\1 (string-ref answer 0) #\9) (for-all char-numeric? (string->list answer))))
        answer
        (begin
          (ask:message "Please enter a natural number (excluding zero).")
          (%number-reader question)))))

(define (%blob? b) (and (buffers:with-buffer b (git-file:revision)) #t))

(define (%action-entries)
  (let* ([b (buffers:current)] [st (and b (%state-of b))])
    (append
      (list (transient:command "b" "Show commits adding lines" addition))
      (if (and b (%blob? b))
          (list (transient:command "r" "Show commits removing lines" removal)
                (transient:command "f" "Show last commits that still have lines" reverse))
          '())
      (if (and b (not (%blob? b)) (or (not st) (buffers:read-only? b))) (list (transient:command "m" "Blame echo" echo)) '())
      (if st (list (transient:command "q" "Quit blaming" quit)) '()))))

(transient:add! menu "Arguments"
  (transient:switch "- w" "Ignore whitespace" "-w")
  (transient:switch "- r" "Do not treat root commits as boundaries" "--root")
  (transient:switch "- P" "Follow only first parent" "--first-parent")
  (transient:valued-switch "- M" "Detect lines moved or copied within a file" "-M" %number-reader)
  (transient:valued-switch "- C" "Detect lines moved or copied between files" "-C" %number-reader))

(transient:add-computed! menu "Actions" %action-entries)
(transient:add-computed! menu "Refresh"
  (lambda () (if (let ([b (buffers:current)]) (and b (%state-of b))) (list (transient:staying-command "c" "Cycle style" cycle-style)) '())))

(transient:add-computed! git-file:menu "Inspect"
  (lambda ()
    (append (list (transient:command "B" "Blame..." show-menu))
            (%action-entries))))

(keys:bind! keymap "C-c C-q" quit)
(keys:bind! read-only-keymap "RET" show-commit)
(keys:bind! read-only-keymap "n" next-chunk)
(keys:bind! read-only-keymap "p" previous-chunk)
(keys:bind! read-only-keymap "N" next-chunk-same-commit)
(keys:bind! read-only-keymap "P" previous-chunk-same-commit)
(keys:bind! read-only-keymap "b" addition)
(keys:bind! read-only-keymap "r" removal)
(keys:bind! read-only-keymap "f" reverse)
(keys:bind! read-only-keymap "B" show-menu)
(keys:bind! read-only-keymap "c" cycle-style)
(keys:bind! read-only-keymap "q" quit)
(keys:bind! read-only-keymap "M-w" copy-hash)
(keys:bind! read-only-keymap "SPC" show-or-scroll-up)
(keys:bind! read-only-keymap "S-SPC" show-or-scroll-down)
(keys:bind! read-only-keymap "DEL" show-or-scroll-down)
(keys:bind! git-file:blob-keymap "b" addition)
(keys:bind! git-file:blob-keymap "r" removal)
(keys:bind! git-file:blob-keymap "f" reverse)
(tables:set! views:gutter-sources %margin (views:gutter-column 20 "git-blame" 25))
(tables:set! web:stylesheets 'git-blame "git-blame/git-blame.css")
(hooks:add! commands:after-command %entered)
(hooks:add! commands:after-command %moved)
(hooks:add! buffers:after-edit %edited)
(hooks:add! git:command-ended %command-ended)
(advice-add! batch-ended %map-edited)
(tables:set! views:span-sources %line-blames 1000)
(hooks:add! chunk-entered %follow-in-commit-buffer)
(hooks:add! chunk-entered %echo-summary)
(hooks:add! files:after-save (lambda (b) (when (%state-of b) (spawn-task (lambda (restore) (%blame! b))))))
(hooks:add! files:after-revert (lambda (b) (when (%state-of b) (spawn-task (lambda (restore) (%blame! b))))))

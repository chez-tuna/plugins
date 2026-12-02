#!tuna
(import (files) (buffers) (document) (views) (layout) (auto-mode) (modes) (keys) (commands) (ask) (next-error) (outline)
        (faces) (kill-ring) (web) (hooks) (options) (tables))

(define %self (current-owner))

(define-enumeration side (old new) sides)

(options:define-option read-only? #f boolean?
  "Whether diff files open read-only, as Emacs's diff-default-read-only.")

(options:define-option jump-to-old-file? #f boolean?
  "Whether diff-mode:goto-source visits the old file by default, as Emacs's diff-jump-to-old-file.")

(options:define-option update-headers? #t boolean?
  "Whether an edit inside a hunk rewrites its @@ -A,B +C,D @@ counts after the command; when #f, they are rewritten when the buffer is saved, as Emacs's diff-update-on-the-fly.")

(options:define-option advance-after-apply? #t boolean?
  "Whether diff-mode:apply-hunk moves to the next hunk, as Emacs's diff-advance-after-apply-hunk.")

(options:define-option confirm-revert-and-kill? #t boolean?
  "Whether diff-mode:revert-and-kill-hunk asks first, as Emacs's diff-ask-before-revert-and-kill-hunk.")

(options:define-option old-revision #f (lambda (v) (or (not v) (procedure? v)))
  "Set locally by the plugin that fills a diff buffer: a procedure of a file's path and a diff-mode:side that returns the buffer of that side's revision of the file, or #f for the file itself, as Emacs's diff-vc-backend and diff-vc-revisions.")

(define-enumeration %diff-kind (git hg) %diff-kinds)

(options:define-option %kind #f (lambda (v) (or (not v) (memq v (enum-set->list (enum-set-universe (%diff-kinds))))))
  "Whether a diff buffer holds git's or Mercurial's diffs, read when its mode is set, as Emacs's diff-buffer-type; set locally.")

(tables:define-table keymap "Keys in diff buffers.")

(tables:define-table read-only-keymap "Single keys in diff buffers while they are read-only.")

(hooks:define-hook mode-hook "Called in each buffer that turns on diff-mode:mode.")

(modes:define-major-mode mode
  (parent modes:fundamental)
  (lighter "Diff")
  (keymap keymap)
  (hook mode-hook))

(modes:define-minor-mode read-only-mode
  "Whether a diff buffer's single keys are on: on while it is read-only, as Emacs's diff-mode-read-only."
  (keymap read-only-keymap))

(buffers:define-layer %faces (priority -10))

;;; Lines of a document

(define %characters (document:unit characters))

(define (%offset doc p) (document:offset doc p %characters))

;; A range edited from the position before a node's opening would take
;; the opening with it, so a character's position is the one right
;; before it.
(define (%position doc k)
  (if (fx< k (%offset doc (document:length doc)))
      (fx- (document:position doc (fx+ k 1) %characters) 1)
      (document:position doc k %characters)))

(define (%start-at doc p)
  (if (char? (document:token doc p)) p (%position doc (%offset doc p))))

;; Each line read through the document costs lookups from its root, so a
;; walk reads its lines' text in blocks, each once.
(define %block-lines 256)

(define-record-type (%block %make-block %block?)
  (sealed #t)
  (fields first text starts base offset linear?))

(define-record-type (%reading %make-reading %reading?)
  (sealed #t)
  (fields (immutable doc %reading-doc) (immutable count %reading-count) (immutable last %reading-last)
          (immutable end %reading-end) (immutable kind %reading-kind) (immutable blocks %reading-blocks)))

(define (%read-lines b)
  (let* ([doc (buffers:document b)] [n (document:line doc (document:length doc))]
         [end (%position doc (%offset doc (document:length doc)))]
         [last (if (fx>= (%start-at doc (document:line-start doc n)) end) (fx- n 1) n)])
    (%make-reading doc n last end (buffers:with-buffer b (%kind)) (make-eqv-hashtable))))

(define (%line-starts text count)
  (let ([starts (make-fxvector (fx+ count 1) (string-length text))])
    (fxvector-set! starts 0 0)
    (let loop ([i 0] [j 1])
      (when (and (fx< i (string-length text)) (fx<= j count))
        (if (char=? (string-ref text i) #\newline)
            (begin (fxvector-set! starts j (fx+ i 1)) (loop (fx+ i 1) (fx+ j 1)))
            (loop (fx+ i 1) j))))
    starts))

;; Positions in a block whose tokens are all characters follow from its
;; first; another block's go through the document.
(define (%block-of r line)
  (let ([k (fxquotient (fx- line 1) %block-lines)])
    (or (hashtable-ref (%reading-blocks r) k #f)
        (let* ([doc (%reading-doc r)] [first (fx+ (fx* k %block-lines) 1)]
               [count (fxmin %block-lines (fx+ (fx- (%reading-count r) first) 1))]
               [p0 (%start-at doc (document:line-start doc first))]
               [p1 (if (fx<= (fx+ first count) (%reading-count r)) (document:line-start doc (fx+ first count)) (%reading-end r))]
               [text (document:text doc p0 p1)]
               [block (%make-block first text (%line-starts text count) p0 (%offset doc p0) (fx= (fx- p1 p0) (string-length text)))])
          (hashtable-set! (%reading-blocks r) k block)
          block))))

(define (%block-start block line) (fxvector-ref (%block-starts block) (fx- line (%block-first block))))

(define (%block-end block line)
  (let* ([j (fx- line (%block-first block))] [s (fxvector-ref (%block-starts block) j)]
         [next (fxvector-ref (%block-starts block) (fx+ j 1))] [text (%block-text block)])
    (if (and (fx> next s) (char=? (string-ref text (fx- next 1)) #\newline)) (fx- next 1) next)))

(define (%block-position r block i)
  (if (%block-linear? block)
      (fx+ (%block-base block) i)
      (%position (%reading-doc r) (fx+ (%block-offset block) i))))

(define (%start r line)
  (if (fx> line (%reading-count r))
      (%reading-end r)
      (let ([b (%block-of r line)]) (%block-position r b (%block-start b line)))))

(define (%end r line)
  (if (fx> line (%reading-count r))
      (%reading-end r)
      (let ([b (%block-of r line)]) (%block-position r b (%block-end b line)))))

(define (%line r line)
  (if (fx> line (%reading-count r))
      ""
      (let ([b (%block-of r line)]) (substring (%block-text b) (%block-start b line) (%block-end b line)))))

(define (%first r line)
  (and (fx<= 1 line (%reading-last r))
       (let* ([b (%block-of r line)] [s (%block-start b line)])
         (and (fx< s (%block-end b line)) (string-ref (%block-text b) s)))))

(define (%length r line)
  (if (fx> line (%reading-count r)) 0 (let ([b (%block-of r line)]) (fx- (%block-end b line) (%block-start b line)))))

(define (%text-at? r line column text)
  (and (fx<= 1 line (%reading-count r))
       (let* ([b (%block-of r line)] [s (fx+ (%block-start b line) column)] [k (string-length text)] [t (%block-text b)])
         (and (fx<= (fx+ s k) (%block-end b line))
              (let loop ([i 0]) (or (fx= i k) (and (char=? (string-ref t (fx+ s i)) (string-ref text i)) (loop (fx+ i 1)))))))))

(define (%at? r line prefix) (and (fx<= line (%reading-last r)) (%text-at? r line 0 prefix)))

(define (%line-is? r line text) (and (fx= (%length r line) (string-length text)) (%text-at? r line 0 text)))

(define (%line-of r p) (document:line (%reading-doc r) p))

(define (%line-offset r line)
  (if (fx> line (%reading-count r))
      (%offset (%reading-doc r) (%reading-end r))
      (let ([b (%block-of r line)]) (fx+ (%block-offset b) (%block-start b line)))))

(define (%column r p)
  (fxmax 0 (fx- (%offset (%reading-doc r) p) (%line-offset r (%line-of r p)))))

(define (%place r line column)
  (let ([b (%block-of r line)]) (%block-position r b (fx+ (%block-start b line) column))))

(define (%for-lines r from proc)
  (let loop ([line from])
    (when (fx<= line (%reading-last r))
      (let* ([b (%block-of r line)] [s (%block-start b line)] [e (%block-end b line)])
        (when (proc line (%block-position r b s) (%block-position r b e) (and (fx< s e) (string-ref (%block-text b) s)))
          (loop (fx+ line 1)))))))

;;; Hunk headers, as Emacs's diff-hunk-header-re-unified

(define-record-type (%header %make-header %header?)
  (sealed #t)
  (fields old-start old-count new-start new-count tail))

(define (%at-index? s i text)
  (let ([k (string-length text)])
    (and (fx<= (fx+ i k) (string-length s))
         (let loop ([j 0]) (or (fx= j k) (and (char=? (string-ref s (fx+ i j)) (string-ref text j)) (loop (fx+ j 1))))))))

(define (%prefix? prefix s) (%at-index? s 0 prefix))

(define (%digits s i)
  (let loop ([j i] [v 0])
    (if (and (fx< j (string-length s)) (char<=? #\0 (string-ref s j) #\9))
        (loop (fx+ j 1) (+ (* v 10) (fx- (char->integer (string-ref s j)) 48)))
        (values (and (fx> j i) v) j))))

(define (%range s i)
  (let-values ([(start j) (%digits s i)])
    (cond
      [(not start) (values #f #f i)]
      [(and (fx< j (string-length s)) (char=? (string-ref s j) #\,))
       (let-values ([(count k) (%digits s (fx+ j 1))])
         (if count (values start count k) (values #f #f i)))]
      [else (values start #f j)])))

(define (%parse-header line)
  (and (%prefix? "@@ -" line)
       (let-values ([(old-start old-count i) (%range line 4)])
         (and old-start (%at-index? line i " +")
              (let-values ([(new-start new-count j) (%range line (fx+ i 2))])
                (and new-start (%at-index? line j " @@")
                     (%make-header old-start old-count new-start new-count (fx+ j 3))))))))

(define (%hunk-header r line) (and (eqv? (%first r line) #\@) (%parse-header (%line r line))))

(define (%hunk-start? r line) (and (%hunk-header r line) #t))

(define (%range-text start count) (if count (string-append (number->string start) "," (number->string count)) (number->string start)))

;;; Hunks and files, as Emacs's diff-end-of-hunk, diff-end-of-file and
;;; diff-file-header-re

(define %hunk-line-chars '(#\- #\+ #\# #\space #\\))

;; One walk gives a hunk's end and both counts, as Emacs's
;; diff-fixup-modifs counts while it walks. While the user edits, the
;; header's counts may be wrong, so this end does not read them: the hunk
;; ends at the first line no hunk holds, less the empty lines before it
;; and git's "-- " signature line.
(define (%tally r body)
  (let loop ([line body] [end body] [old 0] [new 0] [empties 0] [signature? #f])
    (let ([c (%first r line)])
      (cond
        [(or (fx> line (%reading-last r)) (and c (not (memv c %hunk-line-chars))) (%file-header-at? r line))
         (if (and signature? (eq? (%reading-kind r) (%diff-kind git)))
             (values (fx- end 1) (fx- old 1) new)
             (values end old new))]
        [(not c) (loop (fx+ line 1) end old new (fx+ empties 1) signature?)]
        [else
         (let ([old (fx+ old empties (if (memv c '(#\- #\space)) 1 0))] [new (fx+ new empties (if (memv c '(#\+ #\space)) 1 0))])
           (loop (fx+ line 1) (fx+ line 1) old new 0 (and (char=? c #\-) (%line-is? r line "-- "))))]))))

(define (%untrusted-end r body) (let-values ([(end old new) (%tally r body)]) end))

(define (%counted-end r body old-count new-count)
  (let loop ([line body] [old 0] [new 0] [old-end (and (fx= old-count 0) body)] [new-end (and (fx= new-count 0) body)])
    (cond
      [(and old-end new-end) (fxmax old-end new-end)]
      [(fx> line (%reading-last r)) (fxmax (or old-end body) (or new-end body))]
      [else
       (let* ([c (%first r line)] [after (if (eqv? (%first r (fx+ line 1)) #\\) (fx+ line 2) (fx+ line 1))]
              [old (if (and (not old-end) (memv c '(#f #\- #\space))) (fx+ old 1) old)]
              [new (if (and (not new-end) (memv c '(#f #\+ #\space))) (fx+ new 1) new)])
         (loop (fx+ line 1) old new (or old-end (and (fx= old old-count) after)) (or new-end (and (fx= new new-count) after))))])))

(define (%hunk-end r start trusted?)
  (let ([h (%hunk-header r start)] [body (fx+ start 1)])
    (if (and trusted? h (%header-old-count h))
        (%counted-end r body (%header-old-count h) (or (%header-new-count h) 1))
        (%untrusted-end r body))))

(define %junk-prefixes
  '("Index: " "Prereq: " "====================" "diff " "index " "deleted file mode" "new mode" "new file mode" "old mode"
    "=== modified file"))

(define (%junk? r line) (exists (lambda (prefix) (%at? r line prefix)) %junk-prefixes))

(define %not-file-start-chars '(#\- #\+ #\! #\< #\> #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9 #\@ #\* #\space))

(define (%file-header-at? r line)
  (let ([c (%first r line)])
    (and c
         (if (%at? r line "--- ")
             (and (fx> (%length r line) 4) (%at? r (fx+ line 1) "+++ ") (fx> (%length r (fx+ line 1)) 4)
                  (%hunk-start? r (fx+ line 2)))
             (and (not (memv c %not-file-start-chars)) (%hunk-start? r (fx+ line 1)) (fx> (%length r line) 1))))))

(define (%file-header-hunk r line) (if (%at? r line "--- ") (fx+ line 2) (fx+ line 1)))

(define %diff-chars '(#\- #\+ #\# #\! #\< #\> #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9 #\@ #\* #\space #\\))

(define (%diffish? r line) (let ([c (%first r line)]) (and c (memv c %diff-chars) #t)))

(define (%end-of-file r line)
  (let ([after (fx+ (%reading-last r) 1)])
    (let find ([q line])
      (cond
        [(fx> q (%reading-last r)) after]
        [(%diffish? r q)
         (let loop ([q (fx+ q 1)])
           (cond
             [(fx> q (%reading-last r)) after]
             [(or (%file-header-at? r q) (not (%diffish? r q))) q]
             [else (loop (fx+ q 1))]))]
        [else (find (fx+ q 1))]))))

(define (%skip-empty r line)
  (if (and (fx<= line (%reading-last r)) (not (%first r line))) (%skip-empty r (fx+ line 1)) line))

(define (%back-over-junk r line)
  (if (and (fx> line 1) (%junk? r (fx- line 1))) (%back-over-junk r (fx- line 1)) line))

(define (%previous-line-where r line ok?)
  (cond [(fx< line 1) #f] [(ok? r line) line] [else (%previous-line-where r (fx- line 1) ok?)]))

(define (%next-line-where r line ok?)
  (cond [(fx> line (%reading-last r)) #f] [(ok? r line) line] [else (%next-line-where r (fx+ line 1) ok?)]))

;; As Emacs's easy-mmode--next and --prev, so next from the last header
;; goes to its end rather than refusing.
(define (%move r p count match? match-last end-of what)
  (let* ([line (%line-of r p)] [at? (and (fx= 0 (%column r p)) (match? r line))])
    (cond
      [(fx< count 0) (%move-back r p (fx- count) match? match-last what)]
      [(fx= count 0) p]
      [else
       (let loop ([q (fx+ line 1)] [k count])
         (cond
           [(fx> q (%reading-last r))
            (if at? (%start r (end-of r line)) (error 'diff-mode (string-append "No next " what)))]
           [(match? r q) (if (fx= k 1) (%start r q) (loop (fx+ q 1) (fx- k 1)))]
           [else (loop (fx+ q 1) k)]))])))

(define (%move-back r p count match? match-last what)
  (let* ([line (%line-of r p)]
         [inside (find (lambda (q) (and (fx>= q 1) (match? r q) (fx< (%start r q) p) (fx< p (%end r (match-last r q)))))
                       (list line (fx- line 1) (fx- line 2)))]
         [p (if inside (%start r inside) p)]
         [count (if inside (fx- count 1) count)])
    (if (fx= count 0)
        p
        (let loop ([q (%line-of r p)] [k count])
          (cond
            [(fx< q 1) (error 'diff-mode (string-append "No previous " what))]
            [(and (match? r q) (fx<= (%end r (match-last r q)) p)) (if (fx= k 1) (%start r q) (loop (fx- q 1) (fx- k 1)))]
            [else (loop (fx- q 1) k)])))))

(define (%next-hunk r p count)
  (%move r p count %hunk-start? (lambda (r q) q) (lambda (r q) (%hunk-end r q #t)) "hunk"))

(define (%next-file r p count)
  (%move r p count %file-header-at? %file-header-hunk %end-of-file "file"))

(define (%header-hunk r line)
  (cond
    [(%hunk-start? r line) line]
    [(find (lambda (q) (and (fx>= q 1) (%file-header-at? r q) (fx<= (%file-header-hunk r q) (fx+ line 2))))
           (list (fx- line 1) line (fx+ line 1)))
     => (lambda (q) (%file-header-hunk r q))]
    [(%junk? r line)
     (let* ([top (let back ([q line]) (if (and (fx> q 1) (%junk? r q)) (back (fx- q 1)) q))]
            [header (%next-line-where r top %file-header-at?)])
       (and header (%file-header-hunk r header)))]
    [else #f]))

(define (%hunk-beginning-or-false r line)
  (or (%header-hunk r line)
      (%previous-line-where r (fx- line 1) %hunk-start?)
      (%next-line-where r (fx+ line 1) %hunk-start?)))

(define (%hunk-beginning r line)
  (or (%hunk-beginning-or-false r line) (error 'diff-mode "Can't find the beginning of the hunk")))

(define (%hunk-bounds r p)
  (let* ([line (%line-of r p)] [start (%hunk-beginning r line)] [end (%hunk-end r start #t)])
    (cond
      [(fx>= (%start r end) p) (values start end)]
      [(%next-line-where r (fxmax line (fx+ start 1)) %hunk-start?) => (lambda (q) (values q (%hunk-end r q #t)))]
      [else (error 'diff-mode "No hunk found")])))

(define (%file-beginning r line)
  (let* ([skipped (let loop ([q line]) (if (and (fx<= q (%reading-last r)) (%junk? r q)) (loop (fx+ q 1)) q))]
         [file (%previous-line-where r skipped %file-header-at?)])
    (unless file
      (error 'diff-mode "Can't find the beginning of the file"))
    (%back-over-junk r file)))

(define (%file-bounds r p)
  (let* ([start (%file-beginning r (%line-of r p))] [end (%skip-empty r (%end-of-file r start))])
    (when (fx> p (%start r end)) (error 'diff-mode "Not inside a file diff"))
    (values start end)))

(define (%some-hunks? r) (and (%next-line-where r 1 %hunk-start?) #t))

;;; File names, as Emacs's diff-hunk-file-names and diff-find-file-name

(define (%name-field line)
  (let ([tab (let loop ([i 0]) (cond [(fx= i (string-length line)) #f] [(char=? (string-ref line i) #\tab) i] [else (loop (fx+ i 1))]))])
    (if tab (substring line 0 tab) line)))

(define (%words line)
  (let loop ([i 0] [start #f] [acc '()])
    (cond
      [(fx= i (string-length line)) (reverse (if start (cons (substring line start i) acc) acc))]
      [(memv (string-ref line i) '(#\space #\tab)) (loop (fx+ i 1) #f (if start (cons (substring line start i) acc) acc))]
      [else (loop (fx+ i 1) (or start i) acc)])))

;; As Emacs's diff-find-source-location, diff-mode:jump-to-old-file?
;; turns every caller's choice of file.
(define (%side-for old?)
  (if (if old? (not (jump-to-old-file?)) (jump-to-old-file?)) (side old) (side new)))

;; Emacs takes a diff line from anywhere above the file's header; one
;; above the hunk before it is another file's, so the search stops there.
(define (%diff-line r header)
  (let back ([q (fx- header 1)])
    (cond [(or (fx< q 1) (%hunk-start? r q)) #f] [(%at? r q "diff ") (%line r q)] [else (back (fx- q 1))])))

(define (%file-names r hunk which)
  (let* ([old? (eq? which (side old))]
         [header (%previous-line-where r hunk %file-header-at?)]
         [pair (and header (%at? r header "--- ")
                    (list (%name-field (substring (%line r header) 4 (%length r header)))
                          (%name-field (substring (%line r (fx+ header 1)) 4 (%length r (fx+ header 1))))))]
         [from-header (if pair (if old? pair (reverse pair)) '())]
         [diff-line (%diff-line r (or header hunk))]
         [from-diff (if diff-line
                        (let ([names (filter (lambda (w) (not (char=? (string-ref w 0) #\-))) (cdr (%words diff-line)))])
                          (if (fx>= (length names) 2)
                              (let ([a (list-ref names (fx- (length names) 2))] [b (list-ref names (fx- (length names) 1))])
                                (if old? (list a b) (list b a)))
                              '()))
                        '())])
    (append from-header from-diff)))

(define (%without-git-prefix name)
  (if (and (fx>= (string-length name) 2) (memv (string-ref name 0) '(#\i #\c #\o #\a #\w #\b)) (char=? (string-ref name 1) #\/))
      (substring name 2 (string-length name))
      name))

(define (%drop-folder name)
  (let loop ([i 0]) (cond [(fx= i (string-length name)) #f] [(char=? (string-ref name i) #\/) (substring name (fx+ i 1) (string-length name))] [else (loop (fx+ i 1))])))

(define (%prefixed-kind? r) (and (%reading-kind r) #t))

(define (%find-file-name b r names which)
  (let* ([folder (files:directory b)]
         [names (if (%prefixed-kind? r) (map %without-git-prefix names) names)]
         [absolute (lambda (f) (files:expanded-path f folder))]
         [found (let try ([fs names])
                  (and (pair? fs)
                       (or (exists (lambda (f) (and (not (string=? f "/dev/null")) (file-regular? (absolute f)) (absolute f))) fs)
                           (and (not (and (%prefixed-kind? r) (eq? which (side new)) (fx> (length fs) 1) (string=? "/dev/null" (cadr fs))))
                                (try (filter values (map %drop-folder fs)))))))]
         [rejected (let ([path (files:path b)])
                     (and path (fx> (string-length path) 4) (string=? ".rej" (substring path (fx- (string-length path) 4) (string-length path)))
                          (let ([source (substring path 0 (fx- (string-length path) 4))]) (and (file-exists? source) source))))])
    (or found rejected
        (let ([file (absolute (if (pair? names) (car names) ""))])
          (ask:file-name (string-append "Use file " file ": ") (path-parent file))))))

;;; Hunk text, as Emacs's diff-hunk-text

(define (%without-final-newline s)
  (let ([n (string-length s)]) (if (and (fx> n 0) (char=? (string-ref s (fx- n 1)) #\newline)) (substring s 0 (fx- n 1)) s)))

(define (%hunk-text r start end dest? point-line point-column)
  (let ([skip (if dest? #\- #\+)] [n (%reading-count r)])
    (let loop ([line (fx+ start 1)] [pieces '()] [written 0]
               [offset (and (or (fx< point-line start) (and (fx= point-line start) (fx= point-column 0))) 0)] [last #f])
      (if (fx>= line end)
          (let ([text (apply string-append (reverse pieces))]) (values text (or offset (string-length text))))
          (let ([c (%first r line)])
            (cond
              [(eqv? c #\\)
               (if (and (not (eqv? last skip)) (pair? pieces)
                        (or (fx>= (fx+ line 1) end) (and (eqv? last #\-) (eqv? (%first r (fx+ line 1)) #\+))))
                   (let ([trimmed (%without-final-newline (car pieces))])
                     (loop (fx+ line 1) (cons trimmed (cdr pieces)) (fx- written (fx- (string-length (car pieces)) (string-length trimmed)))
                           offset c))
                   (loop (fx+ line 1) pieces written offset c))]
              [(eqv? c skip) (loop (fx+ line 1) pieces written offset c)]
              [else
               (let* ([text (if c (%line r line) "")]
                      [piece (string-append (if c (substring text 1 (string-length text)) "") (if (fx< line n) "\n" ""))]
                      [offset (or offset
                                  (and (fx<= point-line line)
                                       (fx+ written (if (fx= point-line line) (fxmin (fxmax 0 (fx- point-column 1)) (string-length piece)) 0))))])
                 (loop (fx+ line 1) (cons piece pieces) (fx+ written (string-length piece)) offset c))]))))))

;;; Finding a hunk's text in its file, as Emacs's diff-find-text and
;;; diff-find-approx-text

(define (%segments text)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length text)) (reverse (cons (substring text start i) acc))]
      [(char=? (string-ref text i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring text start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%matches-on r line segments)
  (let ([n (%length r line)] [first (car segments)])
    (if (null? (cdr segments))
        (let loop ([i (fx- n (string-length first))] [acc '()])
          (if (fx< i 0) acc (loop (fx- i 1) (if (%text-at? r line i first) (cons (fx+ (%line-offset r line) i) acc) acc))))
        (let ([column (fx- n (string-length first))])
          (if (and (fx>= column 0) (%text-at? r line column first)
                   (let check ([q (fx+ line 1)] [segs (cdr segments)])
                     (cond
                       [(fx> q (%reading-count r)) #f]
                       [(null? (cdr segs)) (%text-at? r q 0 (car segs))]
                       [else (and (fx< q (%reading-count r)) (%line-is? r q (car segs)) (check (fx+ q 1) (cdr segs)))])))
              (list (fx+ (%line-offset r line) column))
              '())))))

(define (%offset-line r k) (%line-of r (%position (%reading-doc r) k)))

(define (%closest orig forward backward)
  (cond
    [(and forward backward) (if (fx> (fx- forward orig) (fx- orig backward)) backward forward)]
    [else (or backward forward)]))

(define (%find-text r text orig)
  (let ([segments (%segments text)] [line (%offset-line r orig)] [last (%reading-count r)])
    (let ([forward (let loop ([q line])
                     (and (fx<= q last)
                          (or (find (lambda (k) (fx>= k orig)) (%matches-on r q segments)) (loop (fx+ q 1)))))]
          [backward (let loop ([q line])
                      (and (fx>= q 1)
                           (let ([ks (filter (lambda (k) (fx<= k orig)) (%matches-on r q segments))])
                             (if (pair? ks) (car (last-pair ks)) (loop (fx- q 1))))))])
      (let ([start (%closest orig forward backward)])
        (and start (cons start (fx+ start (string-length text))))))))

(define (%blank? c) (and (memv c '(#\space #\tab #\newline)) #t))

(define (%tokens text)
  (let loop ([i 0] [start #f] [acc '()])
    (cond
      [(fx= i (string-length text)) (reverse (if start (cons (substring text start i) acc) acc))]
      [(%blank? (string-ref text i)) (loop (fx+ i 1) #f (if start (cons (substring text start i) acc) acc))]
      [else (loop (fx+ i 1) (or start i) acc)])))

;; Emacs's pattern is ^[ \t\n]* the tokens apart by [ \t\n]+, then
;; [ \t\n]*\n, so a match ends after the last newline of the blanks that
;; follow the last token.
(define (%approx-end r line tokens)
  (let ([n (%reading-count r)])
    (define (text-of q) (if (fx<= q n) (%line r q) ""))
    (let walk ([q line] [t (text-of line)] [i 0] [tokens tokens] [first? #t])
      (define (blanks q t i newline-end)
        (cond
          [(fx< i (string-length t))
           (if (%blank? (string-ref t i)) (blanks q t (fx+ i 1) newline-end) (values q t i newline-end))]
          [(fx< q n) (blanks (fx+ q 1) (text-of (fx+ q 1)) 0 (%line-offset r (fx+ q 1)))]
          [else (values q t i newline-end)]))
      (let-values ([(q2 t2 i2 newline-end) (blanks q t i #f)])
        (cond
          [(null? tokens) newline-end]
          [(and (not first?) (fx= q2 q) (fx= i2 i)) #f]
          [(%at-index? t2 i2 (car tokens)) (walk q2 t2 (fx+ i2 (string-length (car tokens))) (cdr tokens) #f)]
          [else #f])))))

(define (%find-approx-text r text orig)
  (let* ([tokens (%tokens text)] [line (%offset-line r orig)] [last (%reading-last r)]
         [match (lambda (q) (let ([e (%approx-end r q tokens)]) (and e (cons (%line-offset r q) e))))]
         [forward (let loop ([q (if (fx= (%line-offset r line) orig) line (fx+ line 1))])
                    (and (fx<= q last) (or (match q) (loop (fx+ q 1)))))]
         [backward (let loop ([q (%offset-line r (fxmin (fx+ orig (string-length text)) (%offset (%reading-doc r) (%reading-end r))))])
                     (and (fx>= q 1) (or (match q) (loop (fx- q 1)))))])
    (cond
      [(and forward backward) (if (fx> (fx- (car forward) orig) (fx- orig (car backward))) backward forward)]
      [else (or backward forward)])))

;;; The source of a hunk, as Emacs's diff-find-source-location

(define-record-type (%location %make-location %location?)
  (sealed #t)
  (fields buffer offset start end source source-offset destination destination-offset switched?))

(define (%visit-file path)
  (or (files:buffer-visiting path) (files:visit path)))

;; As Emacs's count-lines: a range that ends inside a line counts it.
(define (%count-lines r a b)
  (let ([lo (fxmin a b)] [hi (fxmax a b)])
    (let ([lo-line (%offset-line r lo)] [hi-line (%offset-line r hi)])
      (fx+ (fx- hi-line lo-line) (if (and (fx< lo hi) (fx> hi (%line-offset r hi-line))) 1 0)))))

;; A target's reading is kept for the whole command, which edits the
;; targets only after finding every hunk, so it stays right.
(define-record-type (%pass %make-pass %pass?)
  (sealed #t)
  (fields buffer reading revision readings))

(define (%pass-of b) (%make-pass b (%read-lines b) (buffers:with-buffer b (old-revision)) (make-eq-hashtable)))

(define (%target-reading pass target)
  (or (eq-hashtable-ref (%pass-readings pass) target #f)
      (let ([t (%read-lines target)]) (eq-hashtable-set! (%pass-readings pass) target t) t)))

(define (%source-location pass point which reverse? names)
  (let* ([b (%pass-buffer pass)] [r (%pass-reading pass)] [revision (%pass-revision pass)]
         [point-line (%line-of r point)] [point-column (%column r point)]
         [start (%hunk-beginning r point-line)] [end (%hunk-end r start #t)]
         [h (or (%hunk-header r start) (error 'diff-mode "Can't find the hunk header"))])
    (let-values ([(old old-offset) (%hunk-text r start end reverse? point-line point-column)]
                 [(new new-offset) (%hunk-text r start end (not reverse?) point-line point-column)])
      (let* ([old-side? (eq? which (side old))]
             [line (if old-side? (%header-old-start h) (%header-new-start h))]
             [file (or (%find-file-name b r (or names (%file-names r start which)) which) (error 'diff-mode "Can't find the file"))]
             [target (or (and old-side? revision (revision file (if reverse? (side new) (side old)))) (%visit-file file))]
             [t (%target-reading pass target)]
             [orig (if (fx<= line (%reading-count t)) (%line-offset t line) (%offset (%reading-doc t) (%reading-end t)))]
             [maybe-old (%find-text t old orig)] [maybe-new (%find-text t new orig)])
        (define (found pos src src-offset dst dst-offset switched?)
          (%make-location target (and pos (%count-lines t orig (car pos)))
                          (if pos (car pos) orig) (if pos (cdr pos) (fx+ orig (string-length old)))
                          src src-offset dst dst-offset switched?))
        ;; An empty side is found anywhere, so it says nothing about
        ;; whether the hunk is applied.
        (cond
          [(and maybe-new maybe-old (not reverse?) (fx> (string-length new) 0)) (found maybe-new new new-offset old old-offset #t)]
          [maybe-old (found maybe-old old old-offset new new-offset #f)]
          [maybe-new (found maybe-new new new-offset old old-offset #t)]
          [(%find-approx-text t old orig) => (lambda (pos) (found pos old old-offset new new-offset #f))]
          [(%find-approx-text t new orig) => (lambda (pos) (found pos new new-offset old old-offset #t))]
          [else (found #f old old-offset new new-offset #f)])))))

(define (%target-position location offset)
  (%position (buffers:document (%location-buffer location)) (fx+ (%location-start location) offset)))

(define (%status-message offset reversed? dry-run?)
  (let ([verb (if dry-run? (if reversed? "already applied" "not yet applied") (if reversed? "undone" "applied"))])
    (cond
      [(not offset) "Hunk text not found"]
      [(fx= offset 0) (string-append "Hunk " verb)]
      [(fx= offset 1) (string-append "Hunk " verb " at offset 1 line")]
      [else (string-append "Hunk " verb " at offset " (number->string offset) " lines")])))

(define (%show-at! target position)
  (let ([view (layout:display-buffer target layout:display-in-other-view)])
    (views:set-point! view position)
    view))

(define (%replace-text! location text)
  (let* ([target (%location-buffer location)] [doc (buffers:document target)])
    (buffers:replace! target (%position doc (%location-start location)) (%position doc (%location-end location)) text)))

;;; Commands

(define (%view who)
  (let ([v (views:current)])
    (unless (and v (views:buffer v) (eq? (modes:major-mode (views:buffer v)) mode))
      (error who "Not in a diff buffer"))
    v))

;; The diff buffer's own commands edit it even while it is read-only,
;; as Emacs's commands bind inhibit-read-only.
(define (%edit-diff! b start end text)
  (buffers:with-read-only-inhibited b (buffers:replace! b start end text)))

(define (%moved! view to) (views:set-point! view (to (%read-lines (views:buffer view)) (views:point view))))

(commands:define-command (hunk-next [count (commands:prefix-number)])
  "Moves point to the next hunk's header; with a count, that many."
  (%moved! (%view 'diff-mode:hunk-next) (lambda (r p) (%next-hunk r p count))))

(commands:define-command (hunk-previous [count (commands:prefix-number)])
  "Moves point to the previous hunk's header; with a count, that many."
  (%moved! (%view 'diff-mode:hunk-previous) (lambda (r p) (%next-hunk r p (fx- count)))))

(commands:define-command (file-next [count (commands:prefix-number)])
  "Moves point to the next file's header; with a count, that many."
  (%moved! (%view 'diff-mode:file-next) (lambda (r p) (%next-file r p count))))

(commands:define-command (file-previous [count (commands:prefix-number)])
  "Moves point to the previous file's header; with a count, that many."
  (%moved! (%view 'diff-mode:file-previous) (lambda (r p) (%next-file r p (fx- count)))))

(define (%region view)
  (let ([m (views:mark view)] [p (views:point view)])
    (and m (not (fx= m p)) (cons (fxmin m p) (fxmax m p)))))

(define (%kill! b start end)
  (kill-ring:push! (list (document:text (buffers:document b) start end)))
  (%edit-diff! b start end ""))

(define (%header-at? r p) (and (fx= 0 (%column r p)) (%hunk-start? r (%line-of r p))))

;; A file's headers go with its only hunk, as Emacs's
;; diff--revert-kill-hunks takes them, so no header is left without one.
(define (%file-header-above r hunk)
  (find (lambda (q) (and (fx>= q 1) (%file-header-at? r q) (fx= (%file-header-hunk r q) hunk))) (list (fx- hunk 1) (fx- hunk 2))))

(define (%kill-range r start end)
  (let ([header (%file-header-above r start)])
    (if header
        (let* ([file-start (%back-over-junk r header)] [file-end (%skip-empty r (%end-of-file r file-start))])
          (if (fx= file-end (%skip-empty r end)) (values file-start file-end) (values start end)))
        (values start end))))

(define (%kill-hunks! view region revert?)
  (let* ([b (views:buffer view)] [r (%read-lines b)])
    (unless (%some-hunks? r) (error 'diff-mode "No hunks"))
    (let-values ([(start end)
                  (if region
                      (let-values ([(first first-end) (%hunk-bounds r (car region))])
                        (values first (if (%header-at? r (cdr region))
                                          (%line-of r (cdr region))
                                          (let-values ([(last last-end) (%hunk-bounds r (cdr region))]) last-end))))
                      (%hunk-bounds r (views:point view)))])
      (when (or (not revert?) (%apply-hunks! b (%start r start) (%start r end) #t #t))
        (let loop ([at start] [begin start] [stop (or (%header-hunk r end) end)])
          (let ([r (%read-lines b)])
            (let*-values ([(hunk-start hunk-end) (%hunk-bounds r (%start r at))]
                          [(from to) (%kill-range r hunk-start hunk-end)])
              (%kill! b (%start r from) (%start r to))
              (let* ([r (%read-lines b)] [begin (fxmin begin from)] [stop (fx- stop (fx- to from))]
                     [next (%hunk-beginning-or-false r from)])
                (views:set-point! view (%start r (or next from)))
                (when (and next (fx>= next begin) (fx< next stop))
                  (loop next begin stop))))))))))

(commands:define-command (hunk-kill)
  "Kills the hunk at point, with its file's headers when it is the file's last hunk; with the region, every hunk it overlaps."
  (let ([v (%view 'diff-mode:hunk-kill)])
    (%kill-hunks! v (%region v) #f)))

(commands:define-command (file-kill)
  "Kills the headers and hunks of the file at point."
  (let* ([v (%view 'diff-mode:file-kill)] [b (views:buffer v)] [r (%read-lines b)])
    (unless (%some-hunks? r) (error 'diff-mode:file-kill "No hunks"))
    (let-values ([(start end) (%file-bounds r (%start r (%hunk-beginning r (%line-of r (views:point v)))))])
      (%kill! b (%start r start) (%start r end))
      (let* ([r (%read-lines b)] [next (%hunk-beginning-or-false r start)])
        (views:set-point! v (%start r (or next start)))))))

(define (%goto-source! view other)
  (let* ([b (views:buffer view)] [r (%read-lines b)] [p (views:point view)]
         [reverse? (not (memv (%first r (%line-of r p)) '(#\- #\<)))]
         [which (%side-for (and other #t))]
         [location (%source-location (%pass-of b) p which reverse? #f)])
    (when (and (pair? other) (> (car other) 8))
      (options:set! jump-to-old-file? (eq? which (side old))))
    location))

(define (%visit-source! view other)
  (let* ([location (%goto-source! view other)] [shown (layout:display-buffer (%location-buffer location))])
    (layout:select! shown)
    (views:set-point! shown (%target-position location (%location-source-offset location)))))

(commands:define-command (goto-source [other (commands:prefix-argument)])
  "Visits the source line of the diff line at point: the new file, or the old one with C-u, diff-mode:jump-to-old-file? swapping the two; C-u C-u also toggles that option. With the old file chosen, a buffer diff-mode:old-revision gives is visited instead."
  (%visit-source! (%view 'diff-mode:goto-source) other))

(commands:define-command (mouse-goto-source [event (keys:command-event)])
  "As diff-mode:goto-source, for the line clicked."
  (unless (keys:event? event)
    (assertion-violation 'diff-mode:mouse-goto-source "not a mouse event" event))
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [p (views:posn-point posn)])
    (when (and view p)
      (layout:select! view)
      (views:set-point! view p)
      (%visit-source! (%view 'diff-mode:mouse-goto-source) #f))))

(commands:define-command (test-hunk [reverse (commands:prefix-argument)])
  "Says whether the hunk at point is applied in its file, and shows the place; with C-u, as if reversed."
  (let* ([v (%view 'diff-mode:test-hunk)] [b (views:buffer v)] [reverse? (and reverse #t)]
         [location (%source-location (%pass-of b) (views:point v) (%side-for #f) reverse? #f)])
    (%show-at! (%location-buffer location) (%target-position location (%location-source-offset location)))
    (ask:message (%status-message (%location-offset location) (if reverse? (not (%location-switched? location)) (%location-switched? location)) #t))))

(define (%backup-file? path)
  (and path (fx> (string-length path) 0) (char=? #\~ (string-ref path (fx- (string-length path) 1)))))

(define %applying-to-backup (make-weak-eq-hashtable))

(define (%deletion? r hunk reverse?)
  (let ([names (%file-names r hunk (if reverse? (side old) (side new)))]) (and (pair? names) (string=? "/dev/null" (car names)))))

(commands:define-command (apply-hunk [reverse (commands:prefix-argument)])
  "Applies the hunk at point to its file's buffer and moves to the next hunk; with C-u, reverse-applies it; with the region, every hunk it overlaps, as diff-mode:apply-buffer, unsaved."
  (let* ([v (%view 'diff-mode:apply-hunk)] [b (views:buffer v)] [reverse? (and reverse #t)] [region (%region v)])
    (if region
        (%apply-hunks! b (car region) (cdr region) reverse? #f)
        (let* ([r (%read-lines b)] [start (%hunk-beginning r (%line-of r (views:point v)))] [start-position (%start r start)]
               [deletion? (%deletion? r start reverse?)]
               [location (%source-location (%make-pass b r #f (make-eq-hashtable)) start-position (%side-for (if deletion? (not reverse?) reverse?)) reverse? #f)]
               [target (%location-buffer location)] [switched? (%location-switched? location)])
          (views:set-point! v start-position)
          (cond
            [(not (%location-offset location)) (error 'diff-mode:apply-hunk "Can't find the text to patch")]
            [(and (%backup-file? (files:path target)) (not (hashtable-ref %applying-to-backup target #f))
                  (not (let ([yes? (ask:yes-or-no? (string-append "Really apply this hunk to " (path-last (files:path target)) "? "))])
                         (when yes? (hashtable-set! %applying-to-backup target #t))
                         yes?)))
             (error 'diff-mode:apply-hunk (if reverse? "Use C-c C-a to apply it to the other file" "Use C-u C-c C-a to apply it to the other file"))]
            [(and switched?
                  (not (begin
                         (%show-at! target (%target-position location (%location-source-offset location)))
                         (ask:y-or-n? (if reverse? "Hunk hasn't been applied yet; apply it now? " "Hunk has already been applied; undo it? ")))))
             (ask:message "(Nothing done)")]
            [(and deletion? (not switched?))
             (let ([path (files:path target)])
               (when (ask:y-or-n? (string-append "Delete file " (files:abbreviated-path path) "? "))
                 (if (files:delete-by-moving-to-trash?) (files:move-to-trash path) (files:delete-file path))
                 (buffers:kill! target)))]
            [else
             (%replace-text! location (%location-destination location))
             (let ([shown (layout:display-buffer target layout:display-in-other-view)])
               (views:set-point! shown (%target-position location (%location-destination-offset location))))
             (ask:message (%status-message (%location-offset location) (if reverse? (not switched?) switched?) #f))
             (when (advance-after-apply?)
               (views:set-point! v (%next-hunk (%read-lines b) (views:point v) 1)))])))))

;; Each target's hunks are applied from its last, so the places found
;; for the others stay right.
(define (%apply-hunks! b start end reverse? save?)
  (let* ([pass (%pass-of b)] [r (%pass-reading pass)] [which (%side-for #f)] [first (%hunk-beginning r (%line-of r start))])
    (let loop ([at first] [names (%file-names r first which)] [edits '()] [failures 0])
      (let* ([location (%source-location pass (%start r at) which reverse? names)]
             [applies? (and (%location-offset location) (not (%location-switched? location)))]
             [edits (if applies? (cons location edits) edits)]
             [failures (if applies? failures (fx+ failures 1))]
             [next (%next-line-where r (fx+ at 1) %hunk-start?)])
        (if (and next (fx< (%start r next) end))
            (loop next (if (%file-header-above r next) (%file-names r next which) names) edits failures)
            (cond
              [(fx= failures 0)
               (let ([targets (fold-left (lambda (acc l) (if (memq (%location-buffer l) acc) acc (cons (%location-buffer l) acc))) '() (reverse edits))])
                 (for-each
                   (lambda (target)
                     (for-each (lambda (l) (%replace-text! l (%location-destination l)))
                               (list-sort (lambda (x y) (fx> (%location-start x) (%location-start y)))
                                          (filter (lambda (l) (eq? (%location-buffer l) target)) edits)))
                     (when save? (files:save-buffer target)))
                   (reverse targets))
                 (ask:message (format "~a ~a buffer~a" (if save? "Saved" "Edited") (length targets) (if (fx= (length targets) 1) "" "s")))
                 #t)]
              [else
               (ask:message (format "~a hunk~a failed; no buffers changed" failures (if (fx= failures 1) "" "s")))
               #f]))))))

(commands:define-command (apply-buffer [reverse (commands:prefix-argument)])
  "Applies every hunk of the buffer, or those the region overlaps, or none when one fails, then saves the buffers it changed; with C-u, reverse-applies them."
  (let* ([v (%view 'diff-mode:apply-buffer)] [region (%region v)] [b (views:buffer v)])
    (%apply-hunks! b (if region (car region) 0) (if region (cdr region) (document:length (buffers:document b))) (and reverse #t) #t)))

(commands:define-command (revert-and-kill-hunk)
  "Reverse-applies the hunk at point, or those the region overlaps, saves their files, and kills the hunks; asks first while diff-mode:confirm-revert-and-kill?."
  (let ([v (%view 'diff-mode:revert-and-kill-hunk)])
    (when (or (not (confirm-revert-and-kill?)) (ask:y-or-n? "Really reverse-apply and kill hunk(s)? "))
      (%kill-hunks! v (%region v) #t))))

;;; Reversing, splitting and counting, as Emacs's diff-reverse-direction,
;;; diff-split-hunk and diff-fixup-modifs

(define (%flip c) (if (char=? c #\-) "+" "-"))

(define (%reversed-hunk r line h)
  (let ([n (%reading-count r)])
    (let loop ([q (fx+ line 1)] [out '()] [run '()] [first #f] [last #f])
      (define (flushed)
        (let ([run (reverse run)])
          (if (and first last (fx< first last))
              (append (list-head run first) (list-tail run last) (list-head (list-tail run first) (fx- last first)))
              run)))
      (define (with-newline q text) (if (fx< q n) (string-append text "\n") text))
      (let ([c (%first r q)])
        (cond
          [(and c (memv c '(#\- #\+)))
           (let ([text (with-newline q (string-append (%flip c) (substring (%line r q) 1 (%length r q))))] [i (length run)])
             (loop (fx+ q 1) out (cons text run) (if (and (char=? c #\-) (not first)) i first) (if (and (char=? c #\+) (not last)) i last)))]
          [(and c (memv c '(#\\ #\#))) (loop (fx+ q 1) out (cons (with-newline q (%line r q)) run) first last)]
          [(and (fx<= q (%reading-last r)) (or (not c) (char=? c #\space)))
           (loop (fx+ q 1) (cons (with-newline q (%line r q)) (append (reverse (flushed)) out)) '() #f #f)]
          [else
           (values q
                   (apply string-append
                          (string-append "@@ -" (%range-text (%header-new-start h) (%header-new-count h))
                                         " +" (%range-text (%header-old-start h) (%header-old-count h)) " @@"
                                         (if (fx< line n) "\n" ""))
                          (reverse (append (reverse (flushed)) out))))])))))

(commands:define-command (reverse-direction)
  "Reverses the diffs of the buffer, or of the region: --- and +++ swapped, removed and added lines swapped, and the header ranges swapped."
  (let* ([v (%view 'diff-mode:reverse-direction)] [b (views:buffer v)] [region (%region v)] [r (%read-lines b)]
         [stop (if region (cdr region) (document:length (buffers:document b)))])
    (let loop ([q (if region (%line-of r (car region)) 1)] [edits '()])
      (define (header-pair? q) (and (%at? r q "--- ") (fx> (%length r q) 4) (%at? r (fx+ q 1) "+++ ") (fx> (%length r (fx+ q 1)) 4)))
      (cond
        [(fx> q (%reading-last r))
         (for-each (lambda (e) (%edit-diff! b (car e) (cadr e) (caddr e))) edits)]
        [(and (%hunk-header r q) (fx< (%end r q) stop))
         (let-values ([(end text) (%reversed-hunk r q (%hunk-header r q))])
           (loop end (cons (list (%start r q) (%start r end) text) edits)))]
        [(and (header-pair? q) (fx< (%end r (fx+ q 1)) stop))
         (let ([minus (%line r q)] [plus (%line r (fx+ q 1))])
           (loop (fx+ q 2)
                 (cons (list (%start r q) (%end r (fx+ q 1))
                             (string-append "--- " (substring plus 4 (string-length plus)) "\n+++ " (substring minus 4 (string-length minus))))
                       edits)))]
        [else (loop (fx+ q 1) edits)]))))

(define (%header-text h old new)
  (string-append "@@ -" (%range-text (%header-old-start h) old) " +" (%range-text (%header-new-start h) new) " @@"))

(define (%fixed-header h old new)
  (and (not (and (eqv? old (%header-old-count h)) (eqv? new (%header-new-count h)))) (%header-text h old new)))

;; An ordinary edit, so it joins the command's edit group and one undo
;; takes back both.
(define (%rewrite-header! b r line h text)
  (%edit-diff! b (%start r line) (%place r line (%header-tail h)) text))

(define (%fix-header! b line)
  (let* ([r (%read-lines b)] [h (%hunk-header r line)])
    (when h
      (let-values ([(end old new) (%tally r (fx+ line 1))])
        (let ([text (%fixed-header h old new)])
          (when text (%rewrite-header! b r line h text)))))))

(define (%count-split r from to chars)
  (let loop ([q from] [k 0])
    (if (fx>= q to) k (loop (fx+ q 1) (if (memv (%first r q) chars) (fx+ k 1) k)))))

(commands:define-command (split-hunk)
  "Splits the hunk at point's line into two hunks, each header counting its own lines."
  (let* ([v (%view 'diff-mode:split-hunk)] [b (views:buffer v)] [r (%read-lines b)] [line (%line-of r (views:point v))])
    (when (%hunk-start? r line) (error 'diff-mode:split-hunk "Can't split at the beginning of a hunk"))
    (let* ([start (and (not (%header-hunk r line)) (%previous-line-where r line %hunk-start?))]
           [h (if start (%hunk-header r start) (error 'diff-mode:split-hunk "Can't find the beginning of the hunk"))]
           [old (%count-split r (fx+ start 1) line '(#\- #\space #\tab))]
           [new (%count-split r (fx+ start 1) line '(#\+ #\space #\tab))])
      (%edit-diff! b (%start r line) (%start r line)
                   (string-append "@@ -" (%range-text (+ (%header-old-start h) old) 1) " +" (%range-text (+ (%header-new-start h) new) 1) " @@\n"))
      (%fix-header! b line)
      (%fix-header! b start)
      (views:set-point! v (%start (%read-lines b) line)))))

;;; Drawing

(define %file-header-prefixes
  '("diff " "index " "--- " "+++ " "old mode " "new mode " "new file mode " "deleted file mode " "similarity index "
    "dissimilarity index " "rename from " "rename to " "copy from " "copy to " "Binary files " "Index: " "==="))

;; Painting starts where no hunk is open, or at a hunk header, since the
;; counts that say which lines a hunk holds are read there.
(define (%restart-line r line)
  (let back ([q line])
    (if (or (fx<= q 1) (%hunk-start? r q) (%at? r q "diff ")) (fxmax q 1) (back (fx- q 1)))))

(define (%paint! b from to)
  (let* ([r (%read-lines b)] [from (%restart-line r from)] [spans '()] [stop #f])
    (define (span! a z face) (when (fx< a z) (set! spans (cons (list a z (list (cons 'face face))) spans))))
    (let ([old 0] [new 0])
      (%for-lines r from
        (lambda (line s e c)
          (let ([text (lambda () (%line r line))])
            (cond
              [(and (fx> line to) (fx= old 0) (fx= new 0) (memv c '(#\@ #\d))
                    (let ([t (text)]) (or (%parse-header t) (%prefix? "diff " t))))
               (set! stop s)
               #f]
              [(and (eqv? c #\@) (%parse-header (text)))
               => (lambda (h)
                    (let ([tail (%place r line (%header-tail h))])
                      (span! s tail "diff-mode.hunk-header")
                      (span! tail e "diff-mode.function"))
                    (set! old (or (%header-old-count h) 1))
                    (set! new (or (%header-new-count h) 1))
                    #t)]
              [(and (or (fx> old 0) (fx> new 0)) (memv c '(#f #\space)))
               (span! s e "diff-mode.context")
               (set! old (fxmax 0 (fx- old 1)))
               (set! new (fxmax 0 (fx- new 1)))
               #t]
              [(and (fx> old 0) (eqv? c #\-)) (span! s e faces:diff.minus) (set! old (fx- old 1)) #t]
              [(and (fx> new 0) (eqv? c #\+)) (span! s e faces:diff.plus) (set! new (fx- new 1)) #t]
              [(eqv? c #\\) (span! s e "diff-mode.no-newline") #t]
              [else
               (let ([t (text)])
                 (span! s e (if (exists (lambda (prefix) (%prefix? prefix t)) %file-header-prefixes) "diff-mode.file-header" "diff-mode.header")))
               (set! old 0)
               (set! new 0)
               #t])))))
    (buffers:set-spans! (buffers:layer b %faces) (%start r from) (or stop (%reading-end r)) (reverse spans))))

;;; Following edits

(define (%diff-buffer? b) (and (buffers:live? b) (eq? (modes:major-mode b) mode)))

(define (%moved p s removed inserted inside)
  (cond [(fx>= p (fx+ s removed)) (fx+ p (fx- inserted removed))] [(fx> p s) inside] [else p]))

(define (%with-edit range s removed inserted)
  (let ([edited (cons s (fx+ s inserted))])
    (if range
        (cons (fxmin (%moved (car range) s removed inserted s) (car edited))
              (fxmax (%moved (cdr range) s removed inserted (fx+ s inserted)) (cdr edited)))
        edited)))

;; Ranges kept apart and sorted, so a command that edits two distant
;; places paints only around them.
(define (%with-range ranges s removed inserted)
  (let loop ([moved (map (lambda (x) (cons (%moved (car x) s removed inserted s) (%moved (cdr x) s removed inserted (fx+ s inserted)))) ranges)]
             [edited (cons s (fx+ s inserted))] [kept '()])
    (cond
      [(null? moved) (list-sort (lambda (x y) (fx< (car x) (car y))) (cons edited kept))]
      [(or (fx< (cdar moved) (car edited)) (fx> (caar moved) (cdr edited))) (loop (cdr moved) edited (cons (car moved) kept))]
      [else (loop (cdr moved) (cons (fxmin (caar moved) (car edited)) (fxmax (cdar moved) (cdr edited))) kept)])))

(define %unpainted (make-weak-eq-hashtable))

(define %command-edits (make-weak-eq-hashtable))

(define %fixing? #f)

(define (%after-edit b edit)
  (when (%diff-buffer? b)
    (let ([s (buffers:edit-start edit)] [removed (buffers:piece-length (buffers:edit-removed edit))]
          [inserted (buffers:piece-length (buffers:edit-inserted edit))])
      (eq-hashtable-set! %unpainted b (%with-range (eq-hashtable-ref %unpainted b '()) s removed inserted))
      (let ([range (eq-hashtable-ref %command-edits b #f)])
        (cond
          [(and (not %fixing?) (commands:this-command) (buffers:with-buffer b (update-headers?)))
           (eq-hashtable-set! %command-edits b (%with-edit range s removed inserted))]
          [range (eq-hashtable-set! %command-edits b (cons (%moved (car range) s removed inserted s)
                                                           (%moved (cdr range) s removed inserted (fx+ s inserted))))])))))

(define (%paint-edited ended)
  (let-values ([(buffers ranges) (hashtable-entries %unpainted)])
    (hashtable-clear! %unpainted)
    (vector-for-each
      (lambda (b ranges)
        (when (%diff-buffer? b)
          (let ([r (%read-lines b)])
            (for-each (lambda (x) (%paint! b (%line-of r (car x)) (%line-of r (cdr x)))) ranges))))
      buffers ranges))
  (ended))

;; As Emacs's diff--track-changes-function, which is handed the changes
;; since the last as one range: only an edit inside one hunk's lines,
;; not its header, changes the header.
(define (%fix-edited! b beg end)
  (let* ([r (%read-lines b)] [line (%line-of r beg)]
         [from (if (and (fx= 0 (%column r beg)) (fx> line 1)) (fx- line 1) line)]
         [start (%hunk-beginning-or-false r from)] [h (and start (%hunk-header r start))])
    (when (and h (fx>= beg (%start r (fx+ start 1))))
      (let-values ([(hunk-end old new) (%tally r (fx+ start 1))])
        (let ([text (%fixed-header h old new)])
          (when (and text (fx>= (%start r hunk-end) end))
            (%rewrite-header! b r start h text)))))))

(define (%after-command command)
  (let-values ([(buffers ranges) (hashtable-entries %command-edits)])
    (hashtable-clear! %command-edits)
    (fluid-let ([%fixing? #t])
      (vector-for-each (lambda (b range) (when (%diff-buffer? b) (%fix-edited! b (car range) (cdr range)))) buffers ranges))))

;;; Mode setup

(define (%fix-all-headers! b)
  (let ([r (%read-lines b)])
    (let loop ([q 1] [edits '()])
      (cond
        [(fx> q (%reading-last r)) (for-each (lambda (e) (%edit-diff! b (car e) (cadr e) (caddr e))) edits)]
        [(%hunk-header r q)
         => (lambda (h)
              (let*-values ([(end old new) (%tally r (fx+ q 1))] [(text) (%fixed-header h old new)])
                (loop (fxmax end (fx+ q 1)) (if text (cons (list (%start r q) (%place r q (%header-tail h)) text) edits) edits))))]
        [else (loop (fx+ q 1) edits)]))))

(define (%before-save b)
  (when (and (%diff-buffer? b) (not (buffers:with-buffer b (update-headers?))) (buffers:modified? b))
    (%fix-all-headers! b)))

(define (%read-only-changed b)
  (when (%diff-buffer? b)
    (buffers:with-buffer b
      (call-as-owner %self (lambda () (options:set-local! read-only-mode (buffers:read-only? b)))))))

(define (next-error-function view n from)
  (let* ([b (views:buffer view)] [r (%read-lines b)]
         [start (if (eq? from (next-error:from start)) (%start r 1) (views:point view))])
    (views:set-point! view (%next-hunk r start n))
    (let* ([location (%goto-source! view #f)]
           [target (%location-buffer location)] [doc (buffers:document target)])
      (next-error:visit-locus b target (%target-position location (%location-source-offset location))
                              (list (list (%position doc (%location-start location)) (%position doc (%location-end location))))))))

(define (outline-source buffer)
  (and (eq? (modes:major-mode buffer) mode)
       (let ([r (%read-lines buffer)] [files '()] [hunks '()])
         (%for-lines r 1
           (lambda (line s e c)
             (cond
               [(and (eqv? c #\-) (%file-header-at? r line)) (set! files (cons line files))]
               [(and (eqv? c #\@) (%hunk-start? r line)) (set! hunks (cons line hunks))])
             #t))
         (let ([hunks (reverse hunks)])
           (define (hunk-entry q) (outline:make-entry (%line r q) 'hunk (%start r q) (%start r (%hunk-end r q #t)) (%start r q)))
           (define (file-name q) (%name-field (substring (%line r (fx+ q 1)) 4 (%length r (fx+ q 1)))))
           (outline:make-outline buffer (buffers:version buffer)
             (let loop ([files (reverse files)] [acc '()])
               (if (null? files)
                   (reverse acc)
                   (let* ([q (car files)] [next (if (pair? (cdr files)) (%back-over-junk r (cadr files)) (fx+ (%reading-last r) 1))]
                          [own (filter (lambda (h) (and (fx> h q) (fx< h next))) hunks)]
                          [end (if (pair? own) (%hunk-end r (car (last-pair own)) #t) next)])
                     (loop (cdr files)
                           (cons (outline:make-parent (outline:make-entry (file-name q) 'file (%start r q) (%start r end) (%start r q))
                                                      (map hunk-entry own))
                                 acc))))))))))

;; Read once, when the mode is set, as Emacs's diff-setup-buffer-type,
;; so an edit does not change how file names are read.
(define (%read-kind b)
  (let ([r (%read-lines b)] [hg? #f] [git? #f])
    (%for-lines r 1
      (lambda (line s e c)
        (when (eqv? c #\d)
          (cond [(%at? r line "diff --git") (set! git? #t)] [(%at? r line "diff -r ") (set! hg? #t)]))
        (not git?)))
    (cond [git? (%diff-kind git)] [hg? (%diff-kind hg)] [else #f])))

(define (%setup)
  (let ([b (buffers:current)])
    (call-as-owner %self
      (lambda ()
        (options:set-local! %kind (%read-kind b))
        (options:set-local! next-error:function next-error-function)
        (when (read-only?) (buffers:set-read-only! b #t))
        (options:set-local! read-only-mode (buffers:read-only? b))
        (hooks:add-local! files:before-save %before-save)))
    (%paint! b 1 (%reading-last (%read-lines b)))))

(hooks:add! mode-hook %setup)
(hooks:add! buffers:after-edit %after-edit)
(hooks:add! buffers:read-only-changed %read-only-changed)
(hooks:add! commands:after-command %after-command)
(hooks:add! outline:sources outline-source)
(advice-add! batch-ended %paint-edited)
(for-each (lambda (extension) (tables:set! auto-mode:file-names extension mode)) '("diff" "diffs" "patch" "rej" "dif" "pat"))
(tables:set! outline:kinds 'file (outline:make-kind "Files" faces:markup.heading))
(tables:set! outline:kinds 'hunk (outline:make-kind "Hunks" faces:function))
(tables:set! web:stylesheets 'diff-mode "diff-mode/diff-mode.css")
(for-each (lambda (k) (keys:bind! keymap (car k) (cdr k)))
          (list (cons "M-n" hunk-next) (cons "M-p" hunk-previous) (cons "M-N" file-next) (cons "M-P" file-previous)
                (cons "M-}" file-next) (cons "M-{" file-previous) (cons "M-k" hunk-kill) (cons "M-K" file-kill)
                (cons "M-RET" goto-source) (cons "M-o" goto-source) (cons "C-c C-c" goto-source)
                (cons "C-c C-a" apply-hunk) (cons "C-c C-t" test-hunk) (cons "C-c C-m a" apply-buffer)
                (cons "C-c M-u" revert-and-kill-hunk) (cons "C-c C-r" reverse-direction) (cons "C-c C-s" split-hunk)
                (cons "<mouse-2>" mouse-goto-source)))
(for-each (lambda (k) (keys:bind! read-only-keymap (car k) (cdr k)))
          (list (cons "n" hunk-next) (cons "p" hunk-previous) (cons "TAB" hunk-next) (cons "S-TAB" hunk-previous)
                (cons "N" file-next) (cons "P" file-previous) (cons "}" file-next) (cons "{" file-previous)
                (cons "k" hunk-kill) (cons "K" file-kill) (cons "RET" goto-source) (cons "o" goto-source)
                (cons "R" reverse-direction) (cons "s" split-hunk) (cons "u" revert-and-kill-hunk) (cons "@" revert-and-kill-hunk)))

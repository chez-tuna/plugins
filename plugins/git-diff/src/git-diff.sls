#!tuna
(import (editing) (git-mode) (git) (diff) (diff-sections) (ui) (buffers) (document) (views) (layout) (modes) (keys)
        (commands) (transient) (status-line) (ask) (faces) (web) (haml) (hooks) (options) (tables))

(define %self (current-owner))

(define-record-type (%spec %make-spec spec?)
  (sealed #t)
  (fields kind range files tag))

(define (unstaged-spec) (%make-spec 'unstaged #f '() #f))

(define staged-spec
  (case-lambda
    [() (staged-spec #f)]
    [(revision)
     (unless (or (not revision) (string? revision))
       (assertion-violation 'git-diff:staged-spec "not a string or #f" revision))
     (%make-spec 'staged revision '() #f)]))

(define range-spec
  (case-lambda
    [(range) (range-spec range '())]
    [(range files)
     (unless (string? range)
       (assertion-violation 'git-diff:range-spec "not a string" range))
     (unless (and (list? files) (for-all string? files))
       (assertion-violation 'git-diff:range-spec "not a list of strings" files))
     (%make-spec 'committed range files #f)]))

(define (%commit-spec name files tag) (%make-spec 'commit name files tag))

;; What merging a revision into HEAD would change, as Magit's
;; magit-merge-preview shows it.
(define (preview-spec revision branch)
  (unless (string? revision)
    (assertion-violation 'git-diff:preview-spec "not a string" revision))
  (unless (or (not branch) (string? branch))
    (assertion-violation 'git-diff:preview-spec "not a string or #f" branch))
  (%make-spec 'preview revision '() branch))

(define (%spec-fields spec) (list (%spec-kind spec) (%spec-range spec) (%spec-files spec) (%spec-tag spec)))



(define-enumeration header (author author-date commit commit-date) %headers)

(define-enumeration related-ref (parents merged contained follows precedes) %related-refs)

(define (%list-of names) (lambda (v) (and (list? v) (for-all (lambda (x) (memq x (enum-set->list (enum-set-universe names)))) v))))

(options:define-option diffstat? #t boolean? "Whether a diff or commit buffer shows the diffstat; a buffer may set it locally.")

(options:define-option revision-headers (list (header author) (header author-date) (header commit) (header commit-date))
  (%list-of (%headers)) "The header lines a commit buffer shows, values of git-diff:header.")

(options:define-option related-refs
  (list (related-ref parents) (related-ref merged) (related-ref contained) (related-ref follows) (related-ref precedes))
  (%list-of (%related-refs)) "The related-ref rows a commit buffer shows, values of git-diff:related-ref; each is a git run in a task.")

(options:define-option related-branches (git:branch-scope local)
  (lambda (v) (and (memq v '(local all mixed)) #t))
  "Which branches the merged and contained rows list, a value of git:branch-scope.")

(options:define-option patch-spec #f (lambda (v) (or (not v) (spec? v)))
  "The spec of the change a buffer of a mode derived from git-diff:mode shows when its own value is no spec, such as a stash's, set locally; git-patches saves it as a patch.")

(hooks:define-hook sections "Called with a diff buffer's spec; each entry returns a list of section datums shown after the diffstat.")

(hooks:define-hook revision-sections
  "Called in a commit buffer with the repository and the commit's git-diff:commit-reads, by depth; each entry returns a list of section datums. The buffer's own parts are entries: its tag at 10, headers 20, message 30, diffstat 50 and files 60.")

(tables:define-table dwim-targets
  "Section types, as keys, of procedures of a section and a view that show its diff and return true, or return #f.")

(tables:define-table keymap "Keys in diff buffers.")

(hooks:define-hook mode-hook "Called in each diff buffer as its mode is set.")

(modes:define-major-mode mode
  (parent git-mode:mode)
  (lighter "Git Diff")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(tables:define-table revision-keymap "Keys in commit buffers.")

(hooks:define-hook revision-mode-hook "Called in each commit buffer as its mode is set.")

(modes:define-major-mode revision-mode
  (parent mode)
  (lighter "Git Rev")
  (keymap revision-keymap)
  (hook revision-mode-hook)
  (plugin-only #t))

(buffers:define-kind %line)

;; A buffer's own values belong to this plugin whoever asks for the diff,
;; so the user's own local values beat them.
(define (%set-local! . arguments)
  (call-as-owner %self (lambda () (apply options:set-local! arguments))))

(define (%new-side range)
  (let ([dots (%dots range)])
    (and dots
         (let ([after (substring range (fx+ (car dots) (cdr dots)) (string-length range))])
           (if (string=? after "") "HEAD" after)))))

(define (%dots range)
  (let loop ([i 0])
    (cond
      [(fx> (fx+ i 2) (string-length range)) #f]
      [(string=? (substring range i (fx+ i 2)) "..")
       (cons i (if (and (fx< (fx+ i 2) (string-length range)) (char=? (string-ref range (fx+ i 2)) #\.)) 3 2))]
      [else (loop (fx+ i 1))])))

(define (%spec-revisions repository spec)
  (case (%spec-kind spec)
    [(unstaged) '()]
    [(preview) (list "HEAD" (git:merge-tree repository (%spec-range spec)))]
    [(staged) (cons "--cached" (if (%spec-range spec) (list (%spec-range spec)) '()))]
    [else (list (%spec-range spec))]))

(define (%spec-arguments repository spec)
  (append (%spec-revisions repository spec) (if (null? (%spec-files spec)) '() (cons "--" (%spec-files spec)))))

;; From the first parent, so a merge's diff is a patch git apply takes,
;; which git show's combined diff is not.
(define (spec-arguments repository spec)
  (unless (git:repository? repository)
    (assertion-violation 'git-diff:spec-arguments "not a repository" repository))
  (unless (spec? spec)
    (assertion-violation 'git-diff:spec-arguments "not a spec" spec))
  (if (eq? (%spec-kind spec) 'commit)
      (let* ([commit (%spec-range spec)]
             [parent (or (git:resolve-commit repository (string-append commit "^"))
                         (let ([s (utf8->string (git:query repository '("hash-object" "-t" "tree" "/dev/null")))])
                           (substring s 0 (fxmax 0 (fx- (string-length s) 1)))))])
        (append (list parent commit) (if (null? (%spec-files spec)) '() (cons "--" (%spec-files spec)))))
      (%spec-arguments repository spec)))

(define (buffer-spec b)
  (unless (buffers:buffer? b)
    (assertion-violation 'git-diff:buffer-spec "not a buffer" b))
  (let ([spec (buffers:with-buffer b (git-mode:value))])
    (and (spec? spec) (not (eq? (%spec-kind spec) 'commit)) spec)))

(define (buffer-revision b)
  (unless (buffers:buffer? b)
    (assertion-violation 'git-diff:buffer-revision "not a buffer" b))
  (let ([spec (buffers:with-buffer b (git-mode:value))])
    (and (spec? spec) (eq? (%spec-kind spec) 'commit) (%spec-range spec))))

(define (description spec)
  (unless (spec? spec)
    (assertion-violation 'git-diff:description "not a spec" spec))
  (string-append
    (case (%spec-kind spec)
      [(unstaged) "Unstaged changes"]
      [(staged) (if (%spec-range spec) (string-append "Changes from " (%spec-range spec) " to index") "Staged changes")]
      [(preview) (string-append "Preview merge of " (%spec-range spec) " into " (or (%spec-tag spec) "HEAD"))]
      [else (if (%dots (%spec-range spec))
                (string-append "Changes in " (%spec-range spec))
                (string-append "Changes from " (%spec-range spec) " to working tree"))])
    (let ([files (%spec-files spec)])
      (cond
        [(null? files) ""]
        [(null? (cdr files)) (string-append " in file " (car files))]
        [else (string-append " in files " (fold-right (lambda (f rest) (if (string=? rest "") f (string-append f ", " rest))) "" files))]))))

(define (%revision-attributes revision) (if revision `((revision . ,revision)) '()))

(define %file-sections
  (case-lambda
    [(files revision) (%file-sections files revision #f)]
    [(files revision old)
     (map (lambda (f) (diff-sections:file-section f (append (%revision-attributes revision) (if old `((old-revision . ,old)) '()))
                                                  git-mode:file-section))
          files)]))

(define (%diffstat files revision)
  (if (and (diffstat?) (pair? files))
      (list (diff-sections:diffstat-section files (%revision-attributes revision) git-mode:file-section))
      '()))

;; A line's old version, which visiting a removed line opens, is the
;; range's start, or for A...B the merge base, as Magit's
;; magit-split-range reads it.
(define (%old-side repository spec)
  (let ([range (%spec-range spec)])
    (case (%spec-kind spec)
      [(staged) range]
      [(committed)
       (let ([dots (%dots range)])
         (and dots
              (let ([before (let ([a (substring range 0 (car dots))]) (if (string=? a "") "HEAD" a))])
                (if (fx= (cdr dots) 3)
                    (let ([base (git:query repository (list "merge-base" before (%new-side range)))])
                      (let ([s (utf8->string base)]) (substring s 0 (fxmax 0 (fx- (string-length s) 1)))))
                    before))))]
      [else #f])))

(define (%diff-contents repository spec arguments)
  (let ([files (git:diff repository (append arguments (%spec-arguments repository spec)))]
        [revision (and (eq? (%spec-kind spec) 'committed) (%new-side (%spec-range spec)))]
        [old (%old-side repository spec)])
    (append
      (%diffstat files revision)
      (if (null? files) (list (%line '() "No changes\n")) '())
      (%file-sections files revision old)
      (apply append (map (lambda (entry) (entry spec)) (hooks:entries sections))))))

(define (%refresh-diff! b)
  (buffers:with-buffer b
    (let ([contents (%diff-contents (git-mode:repository) (git-mode:value) (git:diff-arguments))])
      (%set-local! git-mode:files (%spec-files (git-mode:value)))
      (buffers:reconcile! b (document:token (buffers:document b) 0) (append contents (git-mode:history-links b)))))
  (diff-sections:refine! b))

(define (%side-in-diff section view)
  (let ([spec (buffers:with-buffer (views:buffer view) (git-mode:value))])
    (and spec (not (eq? (%spec-kind spec) 'preview)) (memq (ui:section-type section) '(file hunk)) (%spec-kind spec))))

(define (%diff-source b)
  (lambda (container external files)
    (let-values ([(repository spec arguments) (buffers:with-buffer b (values (git-mode:repository) (git-mode:value) (git:diff-arguments)))])
      (git:diff-with repository (append arguments (%spec-revisions repository spec)) external files))))

(define (%diff-buffer repository)
  (let ([b (git-mode:buffer repository "git-diff" mode %refresh-diff!)])
    (buffers:with-buffer b
      (%set-local! git-mode:side %side-in-diff diff-sections:source (%diff-source b) git-mode:value-name %value))
    b))

;; A diff git refuses leaves the buffer as it was, and a buffer made for
;; it goes, so a later refresh does not run the refused diff again.
(define (%show-in! b made? spec arguments)
  (let ([was (buffers:with-buffer b (git:diff-arguments))])
    (buffers:with-buffer b (%set-local! git:diff-arguments arguments))
    (guard (c [#t (if made?
                      (buffers:kill! b)
                      (begin
                        (buffers:with-buffer b (%set-local! git:diff-arguments was))
                        (git-mode:restore-value! b)))
                  (raise c)])
      (git-mode:show-value! b spec))))

(define (%change-in-place! b spec arguments)
  (let ([was (buffers:with-buffer b (list (git-mode:value) (git:diff-arguments)))])
    (git-mode:set-value! b spec)
    (buffers:with-buffer b (%set-local! git:diff-arguments arguments))
    (guard (c [#t (git-mode:set-value! b (car was)) (buffers:with-buffer b (%set-local! git:diff-arguments (cadr was))) (raise c)])
      (git-mode:refresh-buffer b))))

(define (show repository spec arguments)
  (unless (git:repository? repository)
    (assertion-violation 'git-diff:show "not a repository" repository))
  (unless (spec? spec)
    (assertion-violation 'git-diff:show "not a spec" spec))
  (unless (and (list? arguments) (for-all string? arguments))
    (assertion-violation 'git-diff:show "not a list of strings" arguments))
  (let* ([made? (not (git-mode:unlocked-buffer repository mode))]
         [b (%diff-buffer repository)])
    (%show-in! b made? spec arguments)
    (for-each (lambda (v) (views:set-point! v 0)) (views:showing b))
    (when (memq (%spec-kind spec) '(unstaged staged))
      (when (null? (filter (lambda (s) (eq? (ui:section-type s) 'file)) (ui:top-sections b)))
        (ask:message "No changes")))
    b))

(define (show-locked repository spec arguments)
  (unless (git:repository? repository)
    (assertion-violation 'git-diff:show-locked "not a repository" repository))
  (unless (spec? spec)
    (assertion-violation 'git-diff:show-locked "not a spec" spec))
  (unless (and (list? arguments) (for-all string? arguments))
    (assertion-violation 'git-diff:show-locked "not a list of strings" arguments))
  (let ([b (git-mode:buffer repository "git-diff" mode %refresh-diff! spec)])
    (buffers:with-buffer b
      (%set-local! git-mode:side %side-in-diff diff-sections:source (%diff-source b) git-mode:value-name %value
                   git:diff-arguments arguments))
    (buffers:rename! b (git-mode:buffer-name b (%value spec)))
    (git-mode:show-value! b spec)
    b))

(define (%line-in-hunk hunk-section index)
  (let ([found #f])
    (document:for-each-child hunk-section (document:node-start hunk-section) (document:node-end hunk-section)
      (lambda (child at)
        (when (and (not found) (document:node? child) (eqv? index (document:node-attribute child 'index #f)))
          (set! found at))))
    found))

;; As Magit's magit-diff--locate-file-position: the hunk line of PATH
;; that shows its new side's LINE, past removed lines, COLUMN into its
;; text; a hunk after the line gives the file's heading, and the last
;; hunk before it gives that hunk's heading. Gives the place and whether
;; it is a changed line, a line of a hunk, or the file's heading; a place
;; on a line is its node's start and the column past the line's prefix.
(define (locate-file-position sections path line column)
  (let ([file (find (lambda (s) (and (eq? (ui:section-type s) 'file) (equal? (ui:section-value s) path))) sections)])
    (if (not file)
        (values #f #f)
        (let loop ([hunks (filter (lambda (s) (eq? (ui:section-type s) 'hunk)) (ui:section-children file))])
          (if (null? hunks)
              (values #f #f)
              (let* ([h (diff-sections:hunk (car hunks))] [begin (diff:hunk-new-start h)] [end (+ begin (diff:hunk-new-count h))]
                     [lines (diff:hunk-lines h)])
                (cond
                  [(> begin line) (values (ui:section-heading-start file) 'file)]
                  [(<= begin line end)
                   (let walk ([i 0] [l begin])
                     (let ([kind (and (fx< i (vector-length lines)) (diff:line-kind (vector-ref lines i)))])
                       (if (and kind (or (< l line) (eq? kind 'removed)))
                           (walk (fx+ i 1) (if (eq? kind 'removed) l (+ l 1)))
                           (let ([at (and kind (%line-in-hunk (car hunks) i))])
                             (if at
                                 (values (cons at (fx+ column 1)) (if (eq? kind 'added) 'line 'hunk))
                                 (values (ui:section-heading-start (car hunks)) 'hunk))))))]
                  [(null? (cdr hunks)) (values (ui:section-heading-start (car hunks)) 'hunk)]
                  [else (loop (cdr hunks))])))))))

(define (goto-file-position buffer path line column)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'git-diff:goto-file-position "not a buffer" buffer))
  (let-values ([(at found) (locate-file-position (ui:top-sections buffer) path line column)])
    (when at
      (go-to-place! buffer at))))

(define (go-to-place! buffer at)
  (let* ([doc (buffers:document buffer)]
         [p (if (pair? at)
                (document:column-position doc (document:line doc (fx+ (car at) 1)) (cdr at) (buffers:with-buffer buffer (views:tab-width)))
                at)])
    (for-each (lambda (v)
                (let reveal ([s (ui:section-at v p)])
                  (when s (ui:show-section! v s) (reveal (ui:section-parent s buffer))))
                (views:set-point! v p))
              (views:showing buffer))))

(define (%show-selected! repository spec arguments)
  (let ([b (show repository spec arguments)])
    (layout:select! (layout:display-buffer b))))

(define (%split s c)
  (let loop ([start 0] [i 0])
    (cond
      [(fx= i (string-length s)) (list (substring s start i))]
      [(char=? (string-ref s i) c) (cons (substring s start i) (loop (fx+ i 1) (fx+ i 1)))]
      [else (loop start (fx+ i 1))])))

(define (%with-files spec files) (%make-spec (%spec-kind spec) (%spec-range spec) files (%spec-tag spec)))

(define (%show-from-menu! spec arguments)
  (let-values ([(files arguments) (git-mode:arguments-files arguments)])
    (%show-selected! (git-mode:current-repository) (%with-files spec files) arguments)))

(define (%check-arguments who arguments)
  (unless (and (list? arguments) (for-all string? arguments))
    (assertion-violation who "not a list of strings" arguments)))

(define (%read-revision question)
  (ask:line-with-candidates question (git:refs (git-mode:current-repository)) #f))

(commands:define-command (unstaged [arguments (transient:arguments menu)])
  "Shows the changes in the working tree that are not staged."
  (%check-arguments 'git-diff:unstaged arguments)
  (%show-from-menu! (unstaged-spec) arguments))

(commands:define-command (staged [choose (commands:prefix-argument)] [arguments (transient:arguments menu)])
  "Shows the staged changes against HEAD; with C-u, reads a revision to show the index against."
  (%check-arguments 'git-diff:staged arguments)
  (%show-from-menu! (staged-spec (and choose (%read-revision "Diff index and commit: "))) arguments))

(commands:define-command (worktree [choose (commands:prefix-argument)] [arguments (transient:arguments menu)])
  "Shows HEAD against the working tree; with C-u, reads the revision."
  (%check-arguments 'git-diff:worktree arguments)
  (%show-from-menu! (range-spec (if choose (%read-revision "Diff working tree and commit: ") "HEAD")) arguments))

(define (%range-default view)
  (let ([s (and view (views:buffer view) (ui:section-at view))])
    (or (and s (memq (ui:section-type s) '(commit)) (ui:section-value s))
        (let ([status (git:status (git-mode:current-repository))]) (git:status-branch status)))))

(commands:define-command (range [range (ask:line-with-candidates "Diff for range: " (git:refs (git-mode:current-repository))
                                                                 (%range-default (views:current)))]
                                [arguments (transient:arguments menu)])
  "Shows the diff of RANGE, A..B or A...B as git reads them, or of a revision against the working tree."
  (unless (string? range)
    (assertion-violation 'git-diff:range "not a string" range))
  (%check-arguments 'git-diff:range arguments)
  (%show-from-menu! (range-spec range) arguments))

(define (%revision-at view)
  (let ([b (and view (views:buffer view))])
    (and b
         (let up ([s (ui:section-at view)])
           (and s (if (memq (ui:section-type s) '(commit branch tag)) (ui:section-value s) (up (ui:section-parent s b))))))))

(define (%commit-name repository revision)
  (or (git:resolve-commit repository revision)
      (error 'git-diff:show-commit (string-append revision " cannot be dereferenced as a commit"))))

(define (%commit-buffer repository)
  (let ([b (git-mode:buffer repository "git-revision" revision-mode %refresh-revision!)])
    (buffers:with-buffer b
      (%set-local! git-mode:side %side-in-revision diff-sections:source (%revision-source b) git-mode:value-name %value))
    b))

(define (%side-in-revision section view)
  (and (memq (ui:section-type section) '(file hunk)) 'committed))

(define (%revision-source b)
  (lambda (container external files)
    (let-values ([(repository commit arguments) (buffers:with-buffer b (values (git-mode:repository) (git-mode:value) (git:diff-arguments)))])
      (git:show-with repository (%spec-range commit) arguments external files))))

(define show-revision
  (case-lambda
    [(repository revision arguments) (show-revision repository revision arguments '())]
    [(repository revision arguments files)
     (unless (git:repository? repository)
       (assertion-violation 'git-diff:show-revision "not a repository" repository))
     (unless (string? revision)
       (assertion-violation 'git-diff:show-revision "not a string" revision))
     (%check-arguments 'git-diff:show-revision arguments)
     (%check-arguments 'git-diff:show-revision files)
     (let* ([commit (%commit-spec (%commit-name repository revision) files (and (git:tag-details repository revision) revision))]
            [made? (not (git-mode:unlocked-buffer repository revision-mode))]
            [b (%commit-buffer repository)])
       (%show-in! b made? commit arguments)
       (for-each (lambda (v) (views:set-point! v 0)) (views:showing b))
       b)]))

(commands:define-command (show-commit [revision (or (and (not (commands:prefix-argument)) (%revision-at (views:current)))
                                                    (%read-revision "Show commit: "))]
                                      [arguments (transient:arguments menu)])
  "Shows the commit buffer of REVISION, by default the commit at point, in another view, and selects it."
  (%check-arguments 'git-diff:show-commit arguments)
  (let-values ([(files arguments) (git-mode:arguments-files arguments)])
    (let ([b (show-revision (git-mode:current-repository) revision arguments files)])
      (layout:select! (layout:display-buffer b)))))

(commands:define-command (visit-commit)
  "Shows the commit at point in the commit buffer, in another view, and selects it."
  (let ([revision (%revision-at (views:current))])
    (unless revision
      (error 'git-diff:visit-commit "There is no thing at point that could be visited"))
    (let ([b (show-revision (git-mode:current-repository) revision (git:diff-arguments))])
      (layout:select! (layout:display-buffer b)))))

(define (%show-or-scroll! who scroll)
  (let ([repository (git-mode:current-repository)])
    (show-or-scroll-revision! repository (or (%revision-at (views:current)) (%read-revision "Show commit: ")) scroll)))

;; As Magit's magit-diff-show-or-scroll: a commit buffer shown with this
;; commit scrolls, else it shows the commit, unselected.
(define (show-or-scroll-revision! repository revision scroll)
  (let* ([name (%commit-name repository revision)]
         [existing (let ([b (git-mode:unlocked-buffer repository revision-mode)])
                     (and b (pair? (views:showing b)) (equal? (%spec-range (buffers:with-buffer b (git-mode:value))) name) b))])
    (if existing
        (let ([v (car (views:showing existing))])
          (guard (c [(views:scroll-limit? c)
                     (views:set-point! v (if (eq? scroll views:scroll-forward!) 0 (views:previous-stop v (document:length (buffers:document existing)))))])
            (scroll v)))
        (layout:display-buffer (show-revision repository revision (git:diff-arguments))))))

(commands:define-command (show-or-scroll-up)
  "Shows the commit at point in the commit buffer without selecting it; when that buffer already shows it, scrolls its view up a page."
  (%show-or-scroll! 'git-diff:show-or-scroll-up views:scroll-forward!))

(commands:define-command (show-or-scroll-down)
  "As git-diff:show-or-scroll-up, scrolling down."
  (%show-or-scroll! 'git-diff:show-or-scroll-down views:scroll-backward!))

(define (%list-diff section view)
  (case (ui:section-type section)
    [(unstaged) (%show-selected! (git-mode:current-repository) (unstaged-spec) (git:diff-arguments)) #t]
    [(staged) (%show-selected! (git-mode:current-repository) (staged-spec) (git:diff-arguments)) #t]
    [(unpushed) (%show-selected! (git-mode:current-repository) (range-spec (string-append (ui:section-value section) "...HEAD")) (git:diff-arguments)) #t]
    [(unpulled) (%show-selected! (git-mode:current-repository) (range-spec (string-append "HEAD..." (ui:section-value section))) (git:diff-arguments)) #t]
    [else #f]))

(commands:define-command (visit-list)
  "Shows the diff of the change list or range at point, in another view, and selects it."
  (let* ([v (views:current)] [b (views:buffer v)])
    (unless (let up ([s (ui:section-at v)]) (and s (or (%list-diff s v) (up (ui:section-parent s b)))))
      (error 'git-diff:visit-list "There is no thing at point that could be visited"))))

(define (%commit-diff section view)
  (let* ([revision (ui:section-value section)] [repository (git-mode:current-repository)]
         [parents (git:details-parents (git:commit-details repository revision))])
    (if (null? parents)
        (layout:select! (let ([b (show-revision repository revision (git:diff-arguments))]) (layout:display-buffer b)))
        (%show-selected! repository (range-spec (string-append revision "^.." revision)) (git:diff-arguments)))
    #t))

(define (%branch-diff section view)
  (let* ([repository (git-mode:current-repository)] [status (git:status repository)]
         [current (git:status-branch status)] [at (ui:section-value section)]
         [show (lambda (range) (%show-selected! repository (range-spec range) (git:diff-arguments)))])
    (cond
      [(not (equal? at current)) (show (string-append (or current "HEAD") "..." at))]
      [(git:upstream repository current) => (lambda (upstream) (show (string-append upstream "..." current)))]
      [(pair? (git:status-entries status)) (show current)]
      [else (layout:select! (layout:display-buffer (show-revision repository current (git:diff-arguments))))])
    #t))

(define (%region-commits view)
  (let ([ss (ui:section-selection view)])
    (and ss (for-all (lambda (s) (eq? (ui:section-type s) 'commit)) ss)
         (begin
           (editing:clear-marks! view)
           (%show-selected! (git-mode:current-repository)
                            (range-spec (string-append (ui:section-value (car (reverse ss))) ".." (ui:section-value (car ss))))
                            (git:diff-arguments))
           #t))))

(define (%same-again view)
  (let ([b (views:buffer view)])
    (cond
      [(eq? (modes:major-mode b) revision-mode)
       (layout:select! (layout:display-buffer b))
       #t]
      [(eq? (modes:major-mode b) mode)
       (%show-selected! (git-mode:current-repository) (buffers:with-buffer b (git-mode:value)) (git:diff-arguments))
       #t]
      [else #f])))

(commands:define-command (dwim [arguments (transient:arguments menu)])
  "Shows the diff of the thing at point: a change list, a commit, a range list, the region's commits, this buffer's diff; else reads a range."
  (%check-arguments 'git-diff:dwim arguments)
  (let* ([v (views:current)] [b (views:buffer v)])
    (unless (or (%region-commits v)
                (%same-again v)
                (let up ([s (ui:section-at v)])
                  (and s (let ([target (tables:ref dwim-targets (ui:section-type s) #f)])
                           (or (and target (target s v)) (up (ui:section-parent s b)))))))
      (commands:run range))))

(define (%default-context repository)
  (let ([c (git:config repository "diff.context")]) (or (and c (string->number c)) 3)))

(define (%context arguments default)
  (let ([u (find (lambda (a) (and (fx> (string-length a) 2) (string=? (substring a 0 2) "-U"))) arguments)])
    (or (and u (string->number (substring u 2 (string-length u)))) default)))

(define (%set-context! n)
  (let* ([b (buffers:current)] [repository (git-mode:current-repository)] [default (%default-context repository)]
         [arguments (remp (lambda (a) (and (fx>= (string-length a) 2) (string=? (substring a 0 2) "-U"))) (git:diff-arguments))])
    (%set-local! git:diff-arguments (if (= n default) arguments (append arguments (list (string-append "-U" (number->string n))))))
    (git-mode:refresh-buffer b)))

(commands:define-command (more-context [count (commands:prefix-number)])
  "Adds COUNT lines of context to every diff of the current Git buffer."
  (%set-context! (max 0 (+ (%context (git:diff-arguments) (%default-context (git-mode:current-repository))) count))))

(commands:define-command (less-context [count (commands:prefix-number)])
  "Removes COUNT lines of context from every diff of the current Git buffer, never below none."
  (%set-context! (max 0 (- (%context (git:diff-arguments) (%default-context (git-mode:current-repository))) count))))

(commands:define-command (default-context)
  "Gives every diff of the current Git buffer the default context."
  (%set-context! (%default-context (git-mode:current-repository))))

(define (%top b type) (find (lambda (s) (eq? (ui:section-type s) type)) (ui:top-sections b)))

(define (%go! view section) (views:set-point! view (ui:section-heading-start section)))

(define (%jump-in-diff! view)
  (let* ([b (views:buffer view)] [s (ui:section-at view)] [stat (%top b 'diffstat)])
    (unless stat
      (error 'git-diff:jump "No diffstat"))
    (cond
      [(and s (eq? (ui:section-type s) 'file) (let ([p (ui:section-parent s b)]) (and p (eq? (ui:section-type p) 'diffstat))))
       (let ([f (find (lambda (t) (and (eq? (ui:section-type t) 'file) (equal? (ui:section-value t) (ui:section-value s)))) (ui:top-sections b))])
         (when f (%go! view f)))]
      [(and s (memq (ui:section-type s) '(file hunk)))
       (let* ([file (if (eq? (ui:section-type s) 'hunk) (ui:section-parent s b) s)]
              [row (find (lambda (r) (equal? (ui:section-value r) (ui:section-value file))) (ui:section-children stat))])
         (when row (ui:show-section! view stat) (%go! view row)))]
      [else (%go! view stat)])))

(commands:define-command (jump)
  "Moves point to the diffstat; on a row of it, to that file's diff; on a file or hunk, to its row. In a commit buffer away from a file, shows the jump menu."
  (let* ([v (views:current)] [b (views:buffer v)] [s (ui:section-at v)])
    (if (and (eq? (modes:major-mode b) revision-mode) (not (and s (memq (ui:section-type s) '(file hunk)))) (not (commands:prefix-argument)))
        (transient:show! jump-menu)
        (%jump-in-diff! v))))

(define (%jump-to! type)
  (let* ([v (views:current)] [s (%top (views:buffer v) type)])
    (unless s
      (error 'git-diff:jump (string-append "No " (symbol->string type))))
    (%go! v s)))

(commands:define-command (jump-to-headers) "Moves point to the commit's headers." (%jump-to! 'headers))
(commands:define-command (jump-to-message) "Moves point to the commit's message." (%jump-to! 'message))
(commands:define-command (jump-to-diffstat) "Moves point to the commit's diffstat." (%jump-to! 'diffstat))

(commands:define-command (jump-to-diff)
  "Moves point to the commit's first file."
  (let* ([v (views:current)] [s (%top (views:buffer v) 'file)])
    (unless s (error 'git-diff:jump "No diff"))
    (%go! v s)))

(transient:define-menu jump-menu "Jumping within a commit buffer." (title "Jump to"))

(define-record-type (%commit-reads %make-commit-reads commit-reads?)
  (sealed #t)
  (fields name tag details files ref-facts related))

(define (%commit-reads-field who accessor)
  (lambda (reads)
    (unless (commit-reads? reads)
      (assertion-violation who "not a commit's reads" reads))
    (accessor reads)))

(define commit-reads-name (%commit-reads-field 'git-diff:commit-reads-name %commit-reads-name))
(define commit-reads-tag (%commit-reads-field 'git-diff:commit-reads-tag %commit-reads-tag))
(define commit-reads-details (%commit-reads-field 'git-diff:commit-reads-details %commit-reads-details))
(define commit-reads-files (%commit-reads-field 'git-diff:commit-reads-files %commit-reads-files))
(define commit-reads-ref-facts (%commit-reads-field 'git-diff:commit-reads-ref-facts %commit-reads-ref-facts))
(define commit-reads-related (%commit-reads-field 'git-diff:commit-reads-related %commit-reads-related))

(define (%read-commit repository name tag arguments files facts)
  (%make-commit-reads name tag (git:commit-details repository name) (git:show repository name arguments files) facts #f))

(define (read-commit repository revision arguments files)
  (unless (git:repository? repository)
    (assertion-violation 'git-diff:read-commit "not a repository" repository))
  (unless (string? revision)
    (assertion-violation 'git-diff:read-commit "not a string" revision))
  (%check-arguments 'git-diff:read-commit arguments)
  (%check-arguments 'git-diff:read-commit files)
  (%read-commit repository (%commit-name repository revision) (and (git:tag-details repository revision) revision)
                arguments files (git:ref-facts repository)))

(define (%with-related reads related)
  (%make-commit-reads (%commit-reads-name reads) (%commit-reads-tag reads) (%commit-reads-details reads) (%commit-reads-files reads)
                      (%commit-reads-ref-facts reads) related))

(define (%check-entry-arguments who repository reads)
  (unless (git:repository? repository)
    (assertion-violation who "not a repository" repository))
  (unless (commit-reads? reads)
    (assertion-violation who "not a commit's reads" reads)))

(define (revision-tag-section repository reads)
  (%check-entry-arguments 'git-diff:revision-tag-section repository reads)
  (%tag-section repository (%commit-reads-tag reads)))

(define (revision-headers-section repository reads)
  (%check-entry-arguments 'git-diff:revision-headers-section repository reads)
  (list (%headers-section (%commit-reads-details reads) (%commit-reads-related reads) (%commit-reads-ref-facts reads))
        (%line '() "\n")))

(define (revision-message-section repository reads)
  (%check-entry-arguments 'git-diff:revision-message-section repository reads)
  (list (%message-section (%commit-reads-details reads)) (%line '() "\n")))

(define (revision-diffstat-section repository reads)
  (%check-entry-arguments 'git-diff:revision-diffstat-section repository reads)
  (%diffstat (%commit-reads-files reads) (%commit-reads-name reads)))

(define (revision-files-section repository reads)
  (%check-entry-arguments 'git-diff:revision-files-section repository reads)
  (%file-sections (%commit-reads-files reads) (%commit-reads-name reads)))

;; The related refs take a git run each, so the buffer shows first and
;; only its headers section is drawn again with them.
(define (%refresh-revision! b)
  (buffers:with-buffer b
    (let* ([repository (git-mode:repository)] [spec (git-mode:value)]
           [reads (%read-commit repository (%spec-range spec) (%spec-tag spec) (git:diff-arguments) (%spec-files spec)
                                (git-mode:buffer-ref-facts b))])
      (%set-local! git-mode:files (%spec-files spec))
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (append (apply append (map (lambda (entry) (entry repository reads)) (hooks:entries revision-sections)))
                (git-mode:history-links b)))
      (let ([headers (ui:find-section b '((headers . #f)))])
        (when (and headers (exists (lambda (r) (memq r '(merged contained follows precedes))) (related-refs)))
          (let ([related (%with-related reads (git:related-refs repository (%spec-range spec) (related-branches)))])
            (buffers:reconcile! b headers (cddr (car (revision-headers-section repository related)))))))))
  (diff-sections:refine! b))

(define (%label text) (%styled '((face . "git-diff.header-label")) text))

(define (%draw-styled node view)
  (haml (:span ([data-face (document:node-attribute node 'face)]) (views:draw-children view node))))

(buffers:define-kind %styled (inline) (draw %draw-styled))

(define (%padded word) (string-append word (make-string (fxmax 1 (fx- 12 (string-length word))) #\space)))

(define (%headers-section details related facts)
  (apply ui:section '((type . headers) (value . #f))
         (append (apply append (map (lambda (label) (list label " ")) (git-mode:ref-labels facts (git:details-refs details))))
                 (list (git:details-name details)))
         (append
           (map (lambda (h)
                  (let-values ([(name value) (case h
                                               [(author) (values "Author:" (git:details-author details))]
                                               [(author-date) (values "AuthorDate:" (git:details-author-date details))]
                                               [(commit) (values "Commit:" (git:details-committer details))]
                                               [else (values "CommitDate:" (git:details-committer-date details))])])
                    (%line '() (%label (%padded name)) value "\n")))
                (revision-headers))
           (if (memq 'parents (related-refs))
               (map (lambda (p)
                      (git-mode:commit-section `((type . commit) (value . ,(git:commit-name p)))
                                               (list (%label (%padded "Parent:")) (git:commit-short-name p) " " (git:commit-subject p))))
                    (git:details-parents details))
               '())
           (if related
               (append
                 (%branches-row "Merged:" (and (memq 'merged (related-refs)) (git:related-merged related)))
                 (%branches-row "Contained:" (and (memq 'contained (related-refs)) (git:related-contained related)))
                 (%tag-row "Follows:" (and (memq 'follows (related-refs)) (git:related-follows related)))
                 (%tag-row "Precedes:" (and (memq 'precedes (related-refs)) (git:related-precedes related))))
               '()))))

(define (%tag-section repository tag)
  (let ([details (and tag (git:tag-details repository tag))])
    (if details
        (let ([lines (%split (git:tag-details-message details) #\newline)])
          (list (apply git-mode:tag-section `((type . tag) (value . ,tag)) (list (%label "Tagger: ") (git:tag-details-tagger details))
                       (append '("") lines '("")))))
        '())))

(define (%branches-row label branches)
  (if (and branches (pair? branches))
      (list (apply %line '() (%label (%padded label))
                   (append (fold-right (lambda (b rest) (if (null? rest) (list b) (cons* b " " rest))) '() branches) '("\n"))))
      '()))

(define (%tag-row label tag)
  (if tag
      (list (%line '() (%label (%padded label)) (car tag) " (" (number->string (cdr tag)) ")\n"))
      '()))

(define (%message-section details)
  (let ([lines (%split (git:details-message details) #\newline)])
    (apply ui:section '((type . message) (value . #f)) (car lines) (cdr lines))))

(define (%refresh-with! files arguments)
  (let ([spec (git-mode:value)])
    (%change-in-place! (buffers:current) (if (and spec (pair? files)) (%with-files spec files) spec) arguments)))

(commands:define-command (refresh [arguments (transient:arguments arguments-menu)])
  "Sets the buffer's diff arguments to ARGUMENTS and rebuilds it; a -- FILES among them limits a diff or commit buffer to those files."
  (%check-arguments 'git-diff:refresh arguments)
  (let-values ([(files arguments) (git-mode:arguments-files arguments)])
    (%refresh-with! files arguments)))

(commands:define-command (set-and-refresh [arguments (transient:arguments arguments-menu)])
  "As git-diff:refresh, and sets git:diff-arguments for the session once git accepts them."
  (%check-arguments 'git-diff:set-and-refresh arguments)
  (let-values ([(files arguments) (git-mode:arguments-files arguments)])
    (%refresh-with! files arguments)
    (call-as-owner %self (lambda () (options:set! git:diff-arguments arguments)))))

(commands:define-command (toggle-refiner [choose (commands:prefix-argument)])
  "Turns the buffer's refiner off, or on again; with C-u, reads which of diff-sections:refiners."
  (let ([b (buffers:current)])
    (cond
      [choose
       (%set-local! diff-sections:refiner
         (ask:choice "Refiner: " (map (lambda (e) (cons (diff-sections:refiner-name (car e)) (car e))) (tables:entries diff-sections:refiners))))]
      [(diff-sections:refiner-of b) (%set-local! diff-sections:refiner #f)]
      [else (call-as-owner %self (lambda () (options:unset-local! diff-sections:refiner)))])
    (git-mode:refresh-buffer b)))

(define (%value spec)
  (string-append
    (case (%spec-kind spec)
      [(unstaged) "unstaged"]
      [(staged) (or (%spec-range spec) "staged")]
      [else (%spec-range spec)])
    (if (null? (%spec-files spec)) "" (fold-left (lambda (value file) (string-append value " " file)) " --" (%spec-files spec)))))

(commands:define-command (toggle-diffstat)
  "Shows or hides the buffer's diffstat."
  (%set-local! diffstat? (not (diffstat?)))
  (git-mode:refresh-buffer (buffers:current)))

(commands:define-command (read-layout [layout (ask:choice "Layout: " (map (lambda (l) (cons (symbol->string l) l)) '(unified split automatic)))])
  "Sets the buffer's diff-sections:layout to LAYOUT, unified, split or automatic."
  (%set-local! diff-sections:layout layout)
  (git-mode:refresh-buffer (buffers:current)))

(define (%diff-spec who)
  (let ([spec (git-mode:value)])
    (unless spec
      (error who "Not in a diff buffer"))
    spec))

(options:define-option %dropped-files '() list? "The files a buffer's file filter dropped, set locally.")

(commands:define-command (toggle-file-filter)
  "Drops the buffer's -- files, or brings them back."
  (let ([spec (%diff-spec 'git-diff:toggle-file-filter)])
    (if (pair? (%spec-files spec))
        (begin (%set-local! %dropped-files (%spec-files spec)) (git-mode:set-value! (buffers:current) (%with-files spec '())))
        (begin (git-mode:set-value! (buffers:current) (%with-files spec (%dropped-files))) (%set-local! %dropped-files '())))
    (git-mode:refresh-buffer (buffers:current))))

(define (%range-sides who spec message)
  (let* ([range (and (eq? (%spec-kind spec) 'committed) (%spec-range spec))] [dots (and range (%dots range))])
    (unless dots
      (error who message))
    (values (substring range 0 (car dots)) (cdr dots) (substring range (fx+ (car dots) (cdr dots)) (string-length range)))))

(commands:define-command (switch-range-type)
  "Turns A..B into A...B, and back."
  (let ([spec (%diff-spec 'git-diff:switch-range-type)])
    (let-values ([(a n b) (%range-sides 'git-diff:switch-range-type spec "No range to change")])
      (%change-in-place! (buffers:current) (range-spec (string-append a (if (= n 2) "..." "..") b) (%spec-files spec)) (git:diff-arguments)))))

(commands:define-command (flip)
  "Turns A..B into B..A."
  (let ([spec (%diff-spec 'git-diff:flip)])
    (let-values ([(a n b) (%range-sides 'git-diff:flip spec "No range to swap")])
      (%change-in-place! (buffers:current) (range-spec (string-append b (if (= n 2) ".." "...") a) (%spec-files spec)) (git:diff-arguments)))))

(define (%argument-entries)
  (list
    (list "Limit arguments"
          (transient:valued-switch "- -" "Limit to files" "-- " (lambda (q) (ask:line "Limit to file,s: ")))
          (transient:valued-switch "- i" "Ignore submodules" "--ignore-submodules="
                                   (lambda (q) (ask:line-with-candidates "Ignore submodules: " '("untracked" "dirty" "all"))))
          (transient:switch "- b" "Ignore whitespace changes" "--ignore-space-change")
          (transient:switch "- w" "Ignore all whitespace" "--ignore-all-space"))
    (list "Context arguments"
          (transient:valued-switch "- U" "Context lines" "-U" (lambda (q) (number->string (ask:number "Context lines: "))))
          (transient:switch "- W" "Show surrounding functions" "--function-context"))
    (list "Tune arguments"
          (transient:valued-switch "- A" "Diff algorithm" "--diff-algorithm="
                                   (lambda (q) (ask:line-with-candidates "Diff algorithm: " '("default" "myers" "minimal" "patience" "histogram"))))
          (transient:switch "- M" "Detect renames" "--find-renames")
          (transient:switch "- C" "Detect copies" "--find-copies")
          (transient:switch "- T" "Use textconv" "--textconv"))))

(transient:define-menu menu "Showing diffs." (title "Diff") (arguments git:diff-arguments))

(transient:define-menu arguments-menu "Changing a Git buffer's diff arguments." (title "Diff arguments") (arguments git:diff-arguments))

(commands:define-command (show-menu)
  "Shows the diff menu."
  (git-mode:current-repository)
  (transient:show! menu))

(commands:define-command (show-arguments-menu)
  "Shows the menu of the buffer's diff arguments."
  (git-mode:current-repository)
  (transient:show! arguments-menu))

(define (%show-description view)
  (let ([b (views:buffer view)])
    (and b (buffers:live? b)
         (cond
           [(eq? (modes:major-mode b) mode) (let ([spec (buffers:with-buffer b (git-mode:value))]) (and spec (description spec)))]
           [(eq? (modes:major-mode b) revision-mode) (%value (buffers:with-buffer b (git-mode:value)))]
           [else #f]))))

(ui:define-segment heading (show %show-description))

(for-each (lambda (m) (for-each (lambda (group) (apply transient:add! m group)) (%argument-entries))) (list menu arguments-menu))
(transient:add! menu "Actions"
  (transient:command "d" "Dwim" dwim)
  (transient:command "r" "Diff range" range)
  (transient:command "u" "Diff unstaged" unstaged)
  (transient:command "s" "Diff staged" staged)
  (transient:command "w" "Diff worktree" worktree)
  (transient:command "c" "Show commit" show-commit))
(transient:add! arguments-menu "Refresh"
  (transient:command "g" "buffer" refresh)
  (transient:command "s" "buffer and set defaults" set-and-refresh))
(transient:add! arguments-menu "Toggle"
  (transient:command "t" "refiner" toggle-refiner)
  (transient:command "S" "diffstat" toggle-diffstat)
  (transient:command "L" "layout" read-layout)
  (transient:command "F" "file filter" toggle-file-filter))
(transient:add-computed! arguments-menu "Toggle"
  (lambda () (if (memq (modes:major-mode (buffers:current)) (list mode revision-mode)) (list (transient:command "b" "buffer lock" git-mode:toggle-lock)) '())))
(transient:add-computed! arguments-menu "Do"
  (lambda ()
    (if (eq? (modes:major-mode (buffers:current)) mode)
        (list (transient:command "r" "switch range type" switch-range-type) (transient:command "f" "flip revisions" flip))
        '())))
(transient:add! jump-menu #f
  (transient:command "h" "Headers" jump-to-headers)
  (transient:command "m" "Message" jump-to-message)
  (transient:command "s" "Diffstat" jump-to-diffstat)
  (transient:command "d" "Diff" jump-to-diff))
(transient:add! git-mode:dispatch-menu #f (transient:command "d" "Diff" show-menu))
(keys:bind! git-mode:keymap "d" show-menu)
(keys:bind! git-mode:keymap "D" show-arguments-menu)
(keys:bind! git-mode:keymap "+" more-context)
(keys:bind! git-mode:keymap "-" less-context)
(keys:bind! git-mode:keymap "0" default-context)
(keys:bind! git-mode:keymap "SPC" show-or-scroll-up)
(keys:bind! git-mode:keymap "S-SPC" show-or-scroll-down)
(keys:bind! git-mode:keymap "DEL" show-or-scroll-down)
(keys:bind! keymap "SPC" views:scroll-up)
(keys:bind! keymap "S-SPC" views:scroll-down)
(keys:bind! keymap "DEL" views:scroll-down)
(keys:bind! keymap "j" jump)
(keys:bind! keymap "C-c C-b" git-mode:back)
(keys:bind! keymap "C-c C-f" git-mode:forward)
(keys:remap! git-mode:commit-section-keys git-mode:visit-thing visit-commit)
(keys:remap! git-mode:branch-section-keys git-mode:visit-thing visit-commit)
(keys:remap! git-mode:tag-section-keys git-mode:visit-thing visit-commit)
(keys:remap! git-mode:change-list-section-keys git-mode:visit-thing visit-list)
(keys:remap! git-mode:range-list-section-keys git-mode:visit-thing visit-list)
(hooks:add! revision-sections revision-tag-section 10)
(hooks:add! revision-sections revision-headers-section 20)
(hooks:add! revision-sections revision-message-section 30)
(hooks:add! revision-sections revision-diffstat-section 50)
(hooks:add! revision-sections revision-files-section 60)
(tables:set! dwim-targets 'unstaged %list-diff)
(tables:set! dwim-targets 'staged %list-diff)
(tables:set! dwim-targets 'unpushed %list-diff)
(tables:set! dwim-targets 'unpulled %list-diff)
(tables:set! dwim-targets 'commit %commit-diff)
(tables:set! dwim-targets 'branch %branch-diff)
(tables:set! status-line:segments heading (status-line:left 55))
(tables:set! web:stylesheets 'git-diff "git-diff/git-diff.css")
;; A spec is a buffer's git-mode:value, which a buffer's history and its
;; lock compare with equal?.
(record-type-equal-procedure (record-type-descriptor %spec)
  (lambda (a b equal?) (equal? (%spec-fields a) (%spec-fields b))))
(record-type-hash-procedure (record-type-descriptor %spec)
  (lambda (spec hash) (hash (%spec-fields spec))))

;; Two specs of the same diff are equal?, so a buffer locked to one is
;; found from the other.
(record-type-equal-procedure (record-type-descriptor %spec)
  (lambda (a b equal?) (equal? (%spec-fields a) (%spec-fields b))))
(record-type-hash-procedure (record-type-descriptor %spec)
  (lambda (spec hash) (hash (%spec-fields spec))))

#!tuna
(import (only (files disk) new-line text-format?) (git) (git-mode) (git-diff) (git-log) (git-status) (git-commit) (git-apply) (diff-gutter) (conflicts) (files) (auto-mode) (outline)
        (transient) (syntax) (buffers) (document) (views) (layout) (keys) (commands) (modes) (ask) (jobs) (hooks) (options) (tables))

(define %self (current-owner))

(options:define-option diff-locked? #t boolean?
  "Whether git-file:diff shows the file's diff in a buffer locked to it, as Magit's magit-diff-buffer-file-locked.")

(options:define-option log-locked? #t boolean?
  "Whether git-file:log shows the file's log in a buffer locked to it, as Magit's magit-log-buffer-file-locked.")

(options:define-option revision #f (lambda (v) (or (not v) (string? v)))
  "The version a blob buffer shows, an abbreviated commit or {index}; set locally.")

(options:define-option path #f (lambda (v) (or (not v) (string? v)))
  "The file a blob buffer shows, relative to its repository's root; set locally.")

(options:define-option text-format #f (lambda (v) (or (not v) (text-format? v)))
  "The byte-order mark and line ends a blob buffer's version was read with, which git-file:update-index writes back, as Magit keeps the coding system it read with; set locally.")

(hooks:define-hook blob-hook
  "Called in a new blob buffer after its mode is set, as Magit's magit-find-blob-hook.")

(tables:define-table blob-keymap
  "Keys in a blob buffer while it is read-only.")

(modes:define-minor-mode blob-mode
  "Whether a blob buffer's single keys are on: on while it is read-only, as Magit's magit-blob-mode."
  (keymap blob-keymap)
  (lighter "Blob"))

(define (definition-lines buffer position)
  (let* ([o (outline:get buffer)] [entries (outline:path o position)])
    (and (pair? entries)
         (let* ([e (car (last-pair entries))] [doc (buffers:document buffer)]
                [start (outline:map o (outline:entry-start e))] [end (outline:map o (outline:entry-end e))])
           (cons (document:line doc start) (document:line doc (fxmax start (fx- end 1))))))))

(define (definition-name buffer position) #f)

(jobs:define-worker (%decoder bytes emit)
  (import (files disk))
  (emit (let-values ([(doc format) (decode-bytes bytes)]) (vector doc format))))

(jobs:define-worker (%line-mapper input emit)
  (import (files disk))
  (emit (line-hunks (vector-ref input 0) (vector-ref input 1))))

(define (%call worker input) (call-as-owner %self (lambda () (jobs:call worker input))))

(define (%root repository) (git:repository-root repository))

(define (%relative repository path)
  (let ([root (%root repository)])
    (and (fx> (string-length path) (string-length root)) (string=? (substring path 0 (string-length root)) root)
         (substring path (string-length root) (string-length path)))))

(define (%blob? b) (and (buffers:with-buffer b (revision)) #t))

;; A version's file may sit in a folder the working tree no longer has,
;; where nothing could start.
(define (%blob-directory b)
  (and (buffers:live? b) (%blob? b)
       (buffers:with-buffer b
         (let* ([root (%root (git-mode:repository))] [folder (path-parent (string-append root (path)))])
           (if (file-directory? folder) folder root)))))

(define (%file-of b)
  (cond
    [(not b) (values #f #f)]
    [(%blob? b) (buffers:with-buffer b (values (git-mode:repository) (path)))]
    [(files:path b)
     => (lambda (p)
          (let ([repository (git:find-repository (path-parent p))])
            (if repository (values repository (%relative repository p)) (values #f #f))))]
    [else (values #f #f)]))

(define (%current-file who)
  (let-values ([(repository file) (%file-of (buffers:current))])
    (unless repository (error who "Not visiting a file"))
    (values repository file)))

(define (%tracked? repository file) (and (git:index-entry repository file) #t))

(define (%conflicted? repository file)
  (exists (lambda (l) (let ([fields (%words l)]) (and (fx>= (length fields) 3) (not (string=? (caddr fields) "0")))))
          (%lines (utf8->string (git:query repository (list "ls-files" "-s" "--" file))))))

(define (%lines s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (if (fx< start i) (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (if (fx< start i) (cons (substring s start i) acc) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%words s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (if (fx< start i) (cons (substring s start i) acc) acc))]
      [(memv (string-ref s i) '(#\space #\tab)) (loop (fx+ i 1) (fx+ i 1) (if (fx< start i) (cons (substring s start i) acc) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%first-line bytes) (let ([ls (%lines (utf8->string bytes))]) (if (pair? ls) (car ls) "")))

(define (%staged-changes? repository file)
  (not (string=? "" (%first-line (git:query repository (list "diff" "--cached" "--name-only" "--" file))))))

(define (%short repository revision)
  (let-values ([(status out) (git-mode:try repository (list "rev-parse" "--short" (string-append revision "^{commit}")))])
    (unless (eqv? status 0) (error 'git-file:visit-blob (string-append revision " is not a revision")))
    (%first-line (string->utf8 out))))

(define (%base b)
  (let ([p (files:path b)])
    (and p (not (file-symbolic-link? p))
         (let ([repository (git:find-repository (path-parent p))])
           (and repository
                (let ([file (%relative repository p)])
                  (and file (%tracked? repository file) (not (%conflicted? repository file))
                       (diff-gutter:base (git:working-text repository "HEAD" file) (git:working-text repository "{index}" file)
                                         (lambda (bytes) (git:write-index! repository file bytes))))))))))

(define (%worktree-file b)
  (let ([p (files:path b)])
    (and p (not (%blob? b))
         (let ([repository (git:find-repository (path-parent p))])
           (and repository
                (let ([file (%relative repository p)])
                  (and file (cons repository file))))))))

(define (%file-conflicted? b)
  (let ([f (%worktree-file b)])
    (and f (%conflicted? (car f) (cdr f)))))

;; As vc-git-resolve-when-done: staged only while git still calls the
;; file unmerged, so a save after the merge was aborted stages nothing.
(define (%stage-resolved b)
  (let ([f (%worktree-file b)])
    (when (and f (%conflicted? (car f) (cdr f)))
      (git:stage (car f) (list (cdr f))))))

(define (%refresh-marks repository command)
  (let ([root (%root repository)])
    (for-each (lambda (b)
                (let ([p (files:path b)])
                  (when (and p (%relative repository p)) (diff-gutter:refresh-base! b))))
              (files:buffers))))

(define %blobs (make-hashtable equal-hash equal?))

(define (%blob-name file revision)
  (string-append (path-last file) ".~"
                 (list->string (map (lambda (c) (if (char=? c #\/) #\_ c)) (string->list revision)))
                 "~"))

(define (%place-from from-buffer from-point to-buffer)
  (let* ([from-doc (buffers:document from-buffer)] [to-doc (buffers:document to-buffer)]
         [line (fx- (document:line from-doc from-point) 1)]
         [column (document:column from-doc from-point (buffers:with-buffer from-buffer (views:tab-width)))]
         [to-line (let-values ([(to inside?) (new-line (%call %line-mapper (vector from-doc to-doc)) line)]) to)]
         [last (document:line to-doc (document:length to-doc))])
    (document:column-position to-doc (fxmax 1 (fxmin (fx+ to-line 1) last)) column (buffers:with-buffer to-buffer (views:tab-width)))))

(define (%make-blob! repository short file)
  (let ([bytes (git:blob repository short file)])
    (unless bytes (error 'git-file:visit-blob (string-append file " is not in " short)))
    (let* ([decoded (%call %decoder bytes)] [b (buffers:make (buffers:free-name (%blob-name file short)) (vector-ref decoded 0))])
      (modes:set-major-mode (auto-mode:choose b (string-append (%root repository) file)) b)
      (buffers:with-buffer b
        (call-as-owner %self
          (lambda ()
            (options:set-local! revision short path file git-mode:repository repository files:offer-save? #f
                                diff-gutter:mode #f blob-mode #t text-format (vector-ref decoded 1)))))
      (buffers:set-read-only! b #t)
      (buffers:with-buffer b (blob-hook))
      b)))

(define (%blob-buffer repository revision file)
  (cond
    [(string=? revision "{worktree}") (files:visit (string-append (%root repository) file))]
    [(and (string=? revision "{index}") (%conflicted? repository file)) (files:visit (string-append (%root repository) file))]
    [else
     (let* ([short (if (string=? revision "{index}") revision (%short repository revision))]
            [key (list (%root repository) short file)])
       (let ([b (hashtable-ref %blobs key #f)])
         (cond
           [(and (buffers:buffer? b) (buffers:live? b)) b]
           [(pair? b)
            (suspend (lambda (resume) (hashtable-set! %blobs key (cons resume b))))
            (%blob-buffer repository revision file)]
           [else
            ;; A second visit while the first reads the blob waits for its
            ;; buffer, so a version has one buffer.
            (hashtable-set! %blobs key '(reading))
            (let ([t (current-task)] [made #f])
              (dynamic-wind
                void
                (lambda () (set! made (%make-blob! repository short file)) made)
                (lambda () (unless (memq (task-state t) '(paused woken)) (%woken! key made)))))])))]))

(define (%woken! key made)
  (let ([waiting (hashtable-ref %blobs key '())])
    (if made (hashtable-set! %blobs key made) (hashtable-delete! %blobs key))
    (for-each (lambda (resume) (when (procedure? resume) (resume void))) waiting)))

(define (visit-blob repository revision file)
  (unless (git:repository? repository) (assertion-violation 'git-file:visit-blob "not a repository" repository))
  (unless (string? revision) (assertion-violation 'git-file:visit-blob "not a string" revision))
  (unless (string? file) (assertion-violation 'git-file:visit-blob "not a string" file))
  (let-values ([(from-repository from-file) (%file-of (buffers:current))])
    (let* ([from (buffers:current)] [view (views:current)]
           [from-point (and from view (eq? (views:buffer view) from) (views:point view))]
           [b (%blob-buffer repository revision file)]
           [place (and from-point (not (eq? from b)) from-repository (string=? (%root from-repository) (%root repository))
                       (%place-from from from-point b))])
      (layout:switch-to-buffer b)
      (when place (views:set-point! (layout:selected-view) place))
      b)))

(define (%show-side side other-view?)
  (let ([repository (git-mode:current-repository)])
    (let ([b (%blob-buffer repository (git-mode:diff-side-revision side) (git-mode:diff-side-path side))])
      (if other-view?
          (layout:select! (layout:display-buffer b layout:display-in-other-view))
          (layout:switch-to-buffer b))
      (let* ([v (layout:selected-view)] [doc (buffers:document b)] [last (document:line doc (document:length doc))])
        (views:set-point! v (document:column-position doc (fxmax 1 (fxmin (git-mode:diff-side-line side) last))
                                                      (git-mode:diff-side-column side) (buffers:with-buffer b (views:tab-width)))))
      b)))

(define (%revision-of b) (or (buffers:with-buffer b (revision)) "{worktree}"))

;; As Magit's magit-blob-ancestor: the working tree's version comes
;; after the index's when the file has staged changes, else after HEAD's;
;; a commit's after the previous commit that changed the file.
(define (%ancestor repository revision file)
  (cond
    [(and (string=? revision "{worktree}") (%staged-changes? repository file)) (cons "{index}" file)]
    [(member revision '("{worktree}" "{index}")) (cons (%short repository "HEAD") file)]
    [else (let ([history (git:file-history repository revision file 2)]) (and (pair? (cdr history)) (cadr history)))]))

(define (%path-at-head repository revision file)
  (fold-left
    (lambda (path line)
      (let ([fields (%tab-fields line)])
        (if (and (fx= (length fields) 3) (char=? (string-ref (car fields) 0) #\R) (string=? (cadr fields) path))
            (caddr fields)
            path)))
    file
    (%lines (utf8->string (git:query repository (list "log" "--reverse" "--format=" "--name-status" "-M" "--diff-filter=R"
                                                      (string-append revision "..HEAD")))))))

(define (%tab-fields s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) #\tab) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

;; As Magit's magit-blob-successor: a commit's next version is the newer
;; commit that changed the file, else the index's or the working tree's.
;; The file is followed through its renames to its name at HEAD, where
;; Magit keeps the old name and shows an empty version.
(define (%successor repository revision file)
  (cond
    [(string=? revision "{worktree}") #f]
    [(string=? revision "{index}") (cons "{worktree}" file)]
    [else
     (let ([head-file (%path-at-head repository revision file)])
       (let loop ([history (git:file-history repository "HEAD" head-file)])
         (cond
           [(or (null? history) (null? (cdr history)))
            (cons (if (%staged-changes? repository head-file) "{index}" "{worktree}") head-file)]
           [(string=? (car (cadr history)) revision) (car history)]
           [else (loop (cdr history))])))]))

(define (%step! who step end-message)
  (let* ([b (buffers:current)] [repository (git-mode:current-repository)])
    (let-values ([(r file) (%file-of b)])
      (unless (and file (or (%blob? b) (%tracked? repository file)))
        (error who "Buffer isn't visiting a tracked file"))
      (let ([next (step repository (%revision-of b) file)])
        (unless next (error who end-message))
        (visit-blob repository (car next) (cdr next))
        (unless (member (car next) '("{worktree}" "{index}"))
          (let ([fields (%lines (utf8->string (git:query repository (list "log" "-1" "--format=%s%n%ct" (car next) "--"))))])
            (ask:message (string-append (car fields) " (" (git-mode:age (string->number (cadr fields)) #f) " ago)"))))))))

(commands:define-command (previous-blob)
  "Shows the version of the visited file before this one: from the working tree, the index's when the file has staged changes, else HEAD's; from a commit, the previous commit that changed it, across renames."
  (%step! 'git-file:previous-blob %ancestor "You have reached the beginning of time"))

(commands:define-command (next-blob)
  "Shows the version of the visited file after this one, up to the working tree's."
  (%step! 'git-file:next-blob %successor "You have reached the end of time"))

(define (%read-file-from repository revision question default)
  (let ([files (git:tracked-files repository (if (string=? revision "{worktree}") "{index}" revision))])
    (ask:line-with-candidates (git-mode:question question (and default (member default files) default)) files
                              (and default (member default files) default))))

(define (%revision-default repository)
  (or (git-mode:value-at-point '(commit branch)) (git:status-branch (git:status repository))))

(commands:define-command (visit-revision)
  "Asks for a revision, {worktree} or {index} among them, and a file of it, and shows that version of the file."
  (let* ([repository (git-mode:current-repository)] [default (%revision-default repository)]
         [revision (ask:line-with-candidates (git-mode:question "Find file from revision" default)
                                             (append '("{worktree}" "{index}") (git:refs repository)) default)])
    (let-values ([(r current) (%file-of (buffers:current))])
      (visit-blob repository revision (%read-file-from repository revision "Find file" current)))))

(commands:define-command (visit-file)
  "Shows the working tree's file of a blob, at the line that corresponds."
  (let ([b (buffers:current)])
    (unless (and b (%blob? b)) (error 'git-file:visit-file "Not visiting a blob"))
    (let-values ([(repository file) (%file-of b)])
      (visit-blob repository "{worktree}" file))))

(commands:define-command (refresh-blob)
  "Reads the blob buffer's version again, the index's as it is now for {index}, keeping point's line."
  (let ([b (buffers:current)])
    (unless (and b (%blob? b)) (error 'git-file:refresh-blob "Not visiting a blob"))
    (let-values ([(repository file) (%file-of b)])
      (let ([bytes (git:blob repository (buffers:with-buffer b (revision)) file)])
        (unless bytes (error 'git-file:refresh-blob (string-append file " is gone")))
        (let ([decoded (%call %decoder bytes)])
          (buffers:set-read-only! b #f)
          (buffers:replace! b 0 (document:length (buffers:document b)) (vector-ref decoded 0))
          (buffers:with-buffer b (call-as-owner %self (lambda () (options:set-local! text-format (vector-ref decoded 1)))))
          (buffers:set-read-only! b #t))))))

(commands:define-command (bury-or-kill [bury-only (commands:prefix-argument)])
  "Buries the blob buffer when another view shows it, else kills it; with C-u, only buries it."
  (let ([b (buffers:current)])
    (if (or bury-only (pair? (remq (views:current) (views:showing b))))
        (layout:bury-buffer)
        (buffers:kill! b))))

(commands:define-command (update-index)
  "Asks, then writes an {index} blob buffer's text as the file's index entry, as Magit's magit-update-index."
  (let ([b (buffers:current)])
    (unless (and b (equal? (buffers:with-buffer b (revision)) "{index}"))
      (error 'git-file:update-index (string-append (or (and b (buffers:with-buffer b (path))) "Buffer") " isn't visiting the index")))
    (if (ask:y-or-n? (string-append "Update index with contents of " (buffers:name b) "?"))
        (let-values ([(repository file) (%file-of b)])
          (git:write-index! repository file
            (%call %encoder (vector (buffers:document b) (buffers:with-buffer b (text-format))))))
        (ask:message "Abort"))))

(jobs:define-worker (%encoder input emit)
  (import (files disk))
  (emit (encode-document (vector-ref input 0) (vector-ref input 1))))

(define (%blob-read-only-changed b)
  (when (%blob? b)
    (buffers:with-buffer b
      (call-as-owner %self (lambda () (options:set-local! blob-mode (buffers:read-only? b)))))))

(define (%run repository arguments) (git-mode:run repository arguments) (void))

(commands:define-command (stage)
  "Stages the visited file whole; an ignored file only after asking."
  (let-values ([(repository file) (%current-file 'git-file:stage)])
    (let ([ignored? (not (string=? "" (%first-line (git:query repository (list "ls-files" "--others" "--ignored" "--exclude-standard" "--" file)))))])
      (when (and ignored? (not (ask:y-or-n? "Visited file is ignored; stage anyway?")))
        (error 'git-file:stage "Abort"))
      (%run repository (append '("add") (if ignored? '("--force") '()) (list "--" file))))))

(commands:define-command (unstage)
  "Unstages the visited file whole."
  (let-values ([(repository file) (%current-file 'git-file:unstage)])
    (git:unstage repository (list file))))

(define (%read-file repository question tracked-only?)
  (let-values ([(r current) (%file-of (buffers:current))])
    (let* ([files (append (git:tracked-files repository "{index}") (if tracked-only? '() (map utf8->string (git:untracked repository 'all))))]
           [default (and current (member current files) current)])
      (ask:line-with-candidates (git-mode:question question default) files default))))

(commands:define-command (untrack [force (commands:prefix-argument)])
  "Asks for a tracked file, the visited one by default, and stops tracking it, keeping it in the working tree; with C-u, even with staged and unstaged changes."
  (let* ([repository (git-mode:current-repository)] [file (%read-file repository "Untrack file" #t)])
    (%run repository (append '("rm" "--cached") (if force '("--force") '()) (list "--" file)))))

(define (%folder-of path) (path-parent path))

(commands:define-command (rename)
  "Asks for a file, the visited one by default, and where to move it, and moves it with files:rename-file-through-version-control: with git mv when tracked, else as files:rename-file; its buffer visits the new path."
  (let* ([repository (git-mode:current-repository)] [file (%read-file repository "Rename file" #f)]
         [from (string-append (%root repository) file)]
         [answer (ask:file-name (string-append "Move " file " to destination: ") (string-append (%folder-of from) "/"))]
         [to (if (and (fx> (string-length answer) 0) (char=? (string-ref answer (fx- (string-length answer) 1)) #\/))
                 (string-append answer (path-last file))
                 answer)]
         [visiting (files:buffer-visiting from)])
    (when (and visiting (buffers:modified? visiting)) (error 'git-file:rename (string-append "Save " file " before moving it")))
    (when (file-exists? to) (error 'git-file:rename (string-append to " already exists")))
    (unless (file-directory? (path-parent to))
      (error 'git-file:rename (string-append "Destination directory " (path-parent to) "/ does not exist")))
    (files:rename-file-through-version-control from to)))

;; files has refused a target another buffer visits and asked before
;; replacing an existing one, so -f replaces only what the user agreed
;; to. A folder's state is not checked, as Emacs's vc-rename-file checks
;; only a file's.
(define (%rename-tracked from to)
  (let ([repository (git:find-repository (path-parent from))] [target (git:find-repository (path-parent to))])
    (and repository target (string=? (%root repository) (%root target))
         (let ([file (%relative repository from)] [new (%relative repository to)])
           (and file new (%tracked? repository file)
                (let ([visiting (files:buffer-visiting from)])
                  (when (and visiting (buffers:modified? visiting))
                    (error 'git-file:rename (string-append "Save " file " before moving it")))
                  (when (and (not (file-directory? from)) (%conflicted? repository file))
                    (error 'git-file:rename "Please update files before moving them"))
                  (%run repository (list "mv" "-f" "--" file new))
                  #t))))))

(commands:define-command (delete [force (commands:prefix-argument)])
  "Asks for a file, the visited one by default, and deletes it, asking nothing more: with git rm when tracked, C-u forcing it, else as files:delete-file."
  (let* ([repository (git-mode:current-repository)] [file (%read-file repository "Delete file" #f)])
    (if (%tracked? repository file)
        (%run repository (append '("rm") (if force '("--force") '()) (list "--" file)))
        (files:delete-file (string-append (%root repository) file)))))

(commands:define-command (checkout)
  "Asks for a revision, the blob's or the current branch by default, and a file of it, and checks that file out from it."
  (let* ([repository (git-mode:current-repository)]
         [default (or (let ([b (buffers:current)]) (and b (buffers:with-buffer b (revision)))) (git:status-branch (git:status repository)))]
         [revision (ask:line-with-candidates (git-mode:question "Checkout from revision" default) (git:refs repository) default)])
    (let-values ([(r current) (%file-of (buffers:current))])
      (%run repository (list "checkout" revision "--" (%read-file-from repository revision "Checkout file" current))))))

(define (%point-place b)
  (let ([v (views:current)])
    (if (and v (eq? (views:buffer v) b))
        (let* ([doc (buffers:document b)] [p (views:point v)])
          (values (document:line doc p) (document:column doc p (buffers:with-buffer b (views:tab-width)))))
        (values 1 0))))

(commands:define-command (diff)
  "In a file buffer, saves it and shows HEAD's diff against the working tree limited to the file, point on its line; in a blob, the blob's commit limited to the file."
  (let ([b (buffers:current)])
    (let-values ([(repository file) (%current-file 'git-file:diff)] [(line column) (%point-place b)])
      (if (%blob? b)
          (let ([d (git-diff:show-revision repository (buffers:with-buffer b (revision)) (git:diff-arguments) (list file))])
            (layout:select! (layout:display-buffer d)))
          (begin
            (when (buffers:modified? b) (files:save-buffer b))
            (let* ([spec (git-diff:range-spec "HEAD" (list file))]
                   [d (if (diff-locked?)
                          (git-diff:show-locked repository spec (git:diff-arguments))
                          (git-diff:show repository spec (git:diff-arguments)))])
              (layout:select! (layout:display-buffer d))
              (git-diff:goto-file-position d file line column)))))))

(define (%log-revision repository b)
  (or (let ([r (buffers:with-buffer b (revision))]) (and r (not (string=? r "{index}")) r))
      (git:status-branch (git:status repository))
      "HEAD"))

(commands:define-command (log [follow (commands:prefix-argument)])
  "Shows the log of the blob's revision, or the current branch, limited to the visited file, following renames with C-u or when -f is set; with an active region, the log of the region's lines."
  (let* ([b (buffers:current)] [view (views:current)])
    (let-values ([(repository file) (%current-file 'git-file:log)])
      (let* ([arguments (remove "--graph" (remove "--follow" (git-log:arguments)))]
             [follow? (or follow (member "--follow" (git-log:arguments)))]
             [region (and view (views:mark view) (not (= (views:mark view) (views:point view)))
                          (let* ([doc (buffers:document b)] [lo (fxmin (views:mark view) (views:point view))]
                                 [hi (fxmax (views:mark view) (views:point view))] [last (document:line doc hi)])
                            ;; As Magit's magit-file-region-line-numbers: a region that
                            ;; ends at a line's start holds none of that line.
                            (cons (document:line doc lo) (if (fx= hi (document:line-start doc last)) (fx- last 1) last))))]
             [log-arguments (cond
                              [region (cons (format "-L~a,~a:~a" (car region) (cdr region) file) arguments)]
                              [follow? (cons "--follow" arguments)]
                              [else arguments])]
             [files (if region '() (list file))]
             [revisions (list (%log-revision repository b))])
        (if (log-locked?)
            (git-log:show-locked repository revisions log-arguments files)
            (git-log:show repository revisions log-arguments files))))))

;; git compiles -L's function name as a basic regular expression.
(define (%quoted-name name word-end?)
  (string-append
    (list->string (fold-right (lambda (c acc) (if (memv c (string->list "\\.[]*^$:")) (cons* #\\ c acc) (cons c acc))) '() (string->list name)))
    (if word-end? "\\( \\|$\\)" "")))

;; As Magit's magit-log-trace-definition in Lisp buffers: where a name
;; may hold -, which git's own word match splits at, the name must end
;; at a space or the line's end.
(define (%names-hold-hyphens? b)
  (let ([symbols (syntax:buffer-symbol-characters b)])
    (and symbols (memv #\- (string->list symbols)) #t)))

(commands:define-command (trace)
  "Shows the log of the lines of the definition at point, as the outline has it, mapped to the log's revision; or, when git-file:definition-name gives a name, git's own tracing of that function."
  (let* ([b (buffers:current)] [view (views:current)])
    (let-values ([(repository file) (%current-file 'git-file:trace)])
      (let* ([p (views:point view)] [name (definition-name b p)] [revision (%log-revision repository b)])
        (git-log:show-locked repository (list revision)
          (cons (if name
                    (string-append "-L:" (%quoted-name name (%names-hold-hyphens? b)) ":" file)
                    (let ([lines (definition-lines b p)])
                      (unless lines (error 'git-file:trace "No function at point found"))
                      (let* ([text (git:working-text repository revision file)]
                             [hunks (if text (%call %line-mapper (vector (buffers:document b) (vector-ref (%call %decoder text) 0))) #f)])
                        (unless hunks (error 'git-file:trace "Definition at point is not committed"))
                        (let ([start (%committed-line hunks (fx- (car lines) 1))] [end (%committed-line hunks (fx- (cdr lines) 1))])
                          (unless (and start end) (error 'git-file:trace "Definition at point is not committed"))
                          (format "-L~a,~a:~a" (fx+ start 1) (fx+ end 1) file)))))
                (remove "--graph" (remove "--follow" (git-log:arguments))))
          '())))))

;; A buffer line inside a change has no committed line.
(define (%committed-line hunks line)
  (let-values ([(committed inside?) (new-line hunks line)])
    (and (not inside?) committed)))

(commands:define-command (display-repository-buffer)
  "Asks for one of the repository's Git buffers and shows it."
  (let* ([repository (git-mode:current-repository)] [buffers (git-mode:repository-buffers repository)]
         [name (ask:line-with-candidates "Display Git buffer: " (map buffers:name buffers) #f)]
         [b (buffers:find name)])
    (unless b (error 'git-file:display-repository-buffer "No such buffer"))
    (layout:select! (layout:display-buffer b))))

(commands:define-command (diff-menu)
  "Shows the diff menu starting with the visited file as its files."
  (let-values ([(repository file) (%current-file 'git-file:diff-menu)])
    (transient:show! git-diff:menu #f (append (git:diff-arguments) (git-mode:files-argument (list file))))))

(commands:define-command (log-menu)
  "Shows the log menu starting with the visited file as its files."
  (let-values ([(repository file) (%current-file 'git-file:log-menu)])
    (transient:show! git-log:menu #f (append (git-log:arguments) (git-mode:files-argument (list file))))))

(transient:define-menu menu "Git on the visited file, as Magit's magit-file-dispatch." (title "File"))

(transient:define-menu other-menu "Git on files read in the minibuffer, outside a file buffer." (title "File"))

(commands:define-command (dispatch)
  "Shows git-file:menu in a buffer visiting a file in a repository, or a blob, else git-file:other-menu."
  (let-values ([(repository file) (%file-of (buffers:current))])
    (if repository
        (transient:show! menu)
        (transient:show! other-menu))))

(transient:add! menu "File actions"
  (transient:command "s" "Stage" stage)
  (transient:command "u" "Unstage" unstage)
  (transient:command ", x" "Untrack" untrack)
  (transient:command ", r" "Rename" rename)
  (transient:command ", k" "Delete" delete)
  (transient:command ", c" "Checkout" checkout))
(transient:add! menu "Inspect"
  (transient:command "D" "Diff..." diff-menu)
  (transient:command "d" "Diff" diff)
  (transient:command "L" "Log..." log-menu)
  (transient:command "l" "Log" log)
  (transient:command "t" "Trace" trace))
(transient:add! menu "Navigate"
  (transient:command "p" "Prev blob" previous-blob)
  (transient:command "n" "Next blob" next-blob)
  (transient:command "v" "Goto blob" visit-revision)
  (transient:command "V" "Goto file" visit-file)
  (transient:command "g" "Goto status" git-status:show-here)
  (transient:command "G" "Goto magit" display-repository-buffer))
(transient:add! menu "More actions"
  (transient:command "c" "Commit" git-commit:show-menu))
(transient:add! other-menu "File actions"
  (transient:command "s" "Stage" git-apply:stage-files)
  (transient:command "u" "Unstage" git-apply:unstage-files)
  (transient:command "x" "Untrack" untrack)
  (transient:command "r" "Rename" rename)
  (transient:command "k" "Delete" delete)
  (transient:command "c" "Checkout" checkout))
(transient:add-computed! other-menu "Navigate"
  (lambda ()
    (append
      (let ([b (buffers:current)]) (if (and b (git-status:buffer? b)) '() (list (transient:command "g" "Goto status" git-status:show-here))))
      (list (transient:command "G" "Goto magit" display-repository-buffer)))))

(keys:bind! keys:global "C-c M-g" dispatch)
(keys:bind! blob-keymap "g" refresh-blob)
(keys:bind! blob-keymap "p" previous-blob)
(keys:bind! blob-keymap "n" next-blob)
(keys:bind! blob-keymap "q" bury-or-kill)
(hooks:add! diff-gutter:base-finders %base)
(hooks:add! conflicts:file-checks %file-conflicted?)
(hooks:add! conflicts:resolved %stage-resolved)
(hooks:add! git:command-ended %refresh-marks)
(hooks:add! git-mode:visitors %show-side)
(hooks:add! files:directory-finders %blob-directory)
(hooks:add! files:renamers %rename-tracked)
(hooks:add! buffers:read-only-changed %blob-read-only-changed)

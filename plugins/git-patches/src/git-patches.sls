#!tuna
(import (git) (git-mode) (git-diff) (with-editor) (files) (transient) (ask) (buffers) (layout) (modes) (keys) (commands)
        (options))

(options:define-option am-arguments '("--3way") (lambda (v) (and (list? v) (for-all string? v)))
  "The arguments the menu that applies mailed patches starts with.")

(options:define-option save-arguments (lambda (arguments) (remp (lambda (a) (string=? a "--stat")) arguments)) procedure?
  "A procedure of a diff buffer's arguments that returns those git-patches:save uses without C-u.")

(transient:define-menu menu "Making patch files from commits, applying them, and saving a diff as one." (title "Patch"))

(transient:define-menu create-menu "Making patch files from commits with git format-patch." (title "Create patches")
  (incompatible ("--subject-prefix=" "--rfc")))

(transient:define-menu apply-menu "Applying a patch file with git apply." (title "Apply patch"))

(transient:define-menu am-menu "Applying mailed patches as commits with git am." (title "Apply patches") (arguments am-arguments))

(define (%root) (git:repository-root (git-mode:current-repository)))

(define (%file-at-point) (git-mode:value-at-point '(file)))

(define (%starting? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))

(define (%range? s)
  (let loop ([i 0])
    (and (fx<= (fx+ i 2) (string-length s)) (or (string=? (substring s i (fx+ i 2)) "..") (loop (fx+ i 1))))))

;;; Creating

;; A single commit stands for its own change, as in Magit's
;; magit-patch-create, where git format-patch takes every commit since it.
(define (%read-range)
  (let ([commits (git-mode:region-values 'commit)])
    (if (fx> (length commits) 1)
        (string-append (car (reverse commits)) "^.." (car commits))
        (let ([range (git-mode:read-branch-or-commit "Create patches for range or commit")])
          (if (%range? range) range (string-append range "~.." range))))))

(define (%create-arguments)
  (let-values ([(files arguments) (git-mode:arguments-files (transient:arguments create-menu))])
    (values arguments files)))

(define (%check-strings who items)
  (unless (and (list? items) (for-all string? items))
    (assertion-violation who "not a list of strings" items)))

(define (%with-slash path) (if (and (fx> (string-length path) 0) (char=? (string-ref path (fx- (string-length path) 1)) #\/)) path (string-append path "/")))

(define (%cover-letter root arguments)
  (let ([folder (transient:argument-value arguments "--output-directory=")]
        [reroll (transient:argument-value arguments "--reroll-count=")])
    (string-append (%with-slash (cond [(not folder) root] [(%starting? folder "/") folder] [else (string-append root folder)]))
                   (if reroll (string-append "v" reroll "-") "")
                   "0000-cover-letter.patch")))

(commands:define-command (create [range (%read-range)] [(arguments files) (%create-arguments)])
  "Runs git format-patch for RANGE with ARGUMENTS, limited to FILES, in the repository's root; with --cover-letter, visits the cover letter once git has written it."
  (%check-strings 'git-patches:create (cons range (append arguments files)))
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (git-mode:run repository (append (list "format-patch" range) arguments (cons "--" files)))
        (when (member "--cover-letter" arguments)
          (layout:switch-to-buffer (files:visit (%cover-letter (git:repository-root repository) arguments))))))))

(define (%read-person question)
  (let ([authors (map (lambda (l) (let loop ([i 0]) (cond [(fx= i (string-length l)) l] [(char=? (string-ref l i) #\tab) (substring l (fx+ i 1) (string-length l))] [else (loop (fx+ i 1))])))
                      (git:output-lines (git:query (git-mode:current-repository) '("shortlog" "-n" "-s" "-e" "HEAD"))))])
    (ask:line-with-candidates question authors)))

(define (%read-revision question)
  (git-mode:read-branch-or-commit (substring question 0 (fx- (string-length question) 2))))

(define (%read-choice prompt options)
  (lambda (question) (ask:multiple-choice prompt options)))

(define (%read-folder question)
  (let ([folder (ask:file-name question (%root))])
    (unless (file-directory? folder)
      (error 'git-patches (string-append folder " is not a folder")))
    folder))

;;; Applying a plain patch

(commands:define-command (apply-patch [file (ask:file-name "Apply patch: " (%root) (%file-at-point))] [arguments (transient:arguments apply-menu)])
  "Runs git apply with ARGUMENTS on the patch FILE."
  (%check-strings 'git-patches:apply-patch (cons file arguments))
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository
      (lambda () (git-mode:run repository (append '("apply") arguments (list "--" file)))))))

;;; Saving a diff

(define (%diff-spec who)
  (let* ([b (buffers:current)]
         [spec (and b (modes:derived? (modes:major-mode b) git-diff:mode)
                    (buffers:with-buffer b (let ([v (git-mode:value)]) (if (git-diff:spec? v) v (git-diff:patch-spec)))))])
    (unless spec
      (error who "Only diff buffers can be saved as patches"))
    spec))

(define (%until-files arguments)
  (let loop ([a arguments] [acc '()])
    (if (or (null? a) (string=? (car a) "--")) (values (reverse acc) (if (null? a) '() (cdr a))) (loop (cdr a) (cons (car a) acc)))))

(commands:define-command (save [file (begin (%diff-spec 'git-patches:save) (ask:file-name "Write patch file: " (%root)))]
                               [buffer-arguments? (commands:prefix-argument)])
  "Writes the current diff buffer's diff to FILE as a patch, with the arguments git-patches:save-arguments returns for the buffer's own, or with C-u the buffer's own."
  (%check-strings 'git-patches:save (list file))
  (let* ([spec (%diff-spec 'git-patches:save)] [repository (git-mode:repository)] [own (git:diff-arguments)])
    (let-values ([(revisions files) (%until-files (git-diff:spec-arguments repository spec))])
      (let ([patch (git:query repository (append '("diff") revisions '("-p" "--no-ext-diff")
                                                 (if buffer-arguments? own ((save-arguments) own)) (cons "--" files)))])
        (call-with-port (open-file-output-port file (file-options no-fail)) (lambda (p) (put-bytevector p patch)))))
    (git-mode:refresh-repository repository)))

;;; Asking for a pull

(define (%request-pull-arguments)
  (let* ([repository (git-mode:current-repository)]
         [remote (git-mode:read-remote "Remote")]
         [upstream (let ([branch (git:head-branch repository)]) (and branch (git:upstream repository branch)))]
         [start (git-mode:read-branch-or-commit "Start" upstream)]
         [end (git-mode:read-branch-or-commit "End")])
    (values remote start end)))

(commands:define-command (request-pull [(remote start end) (%request-pull-arguments)])
  "Shows the text of git request-pull from START to END for REMOTE's URL in a buffer, to copy into a mail."
  (%check-strings 'git-patches:request-pull (list remote start end))
  (let* ([repository (git-mode:current-repository)]
         [url (or (git:config repository (string-append "remote." remote ".url")) remote)])
    ;; git request-pull prints its text and exits 1 when the end is not on
    ;; the remote under its own name; Magit's magit-git-insert reads it
    ;; whatever the exit.
    (let* ([text (let-values ([(status out) (git:try-query repository (list "request-pull" start url end))]) (utf8->string out))]
           [name (string-append "*git-request-pull: " (git:repository-name repository) "*")]
           [old (buffers:find name)])
      (when old (buffers:kill! old))
      (layout:switch-to-buffer (buffers:make name text)))))


;;; Applying mailed patches

;; As Magit's magit-am-in-progress-p: the menu draws from it, and the
;; whole state would read every patch git am has left.
(define (%applying?)
  (let ([r (git-mode:find-current-repository)])
    (and r (file-exists? (string-append (git:repository-git-folder r) "rebase-apply/applying")))))

(define (%not-applying?) (not (%applying?)))

(define (%am! arguments)
  (git-mode:start (git-mode:current-repository) (cons "am" arguments) (lambda (command) (void)) (with-editor:environment "GIT_EDITOR"))
  (void))

(define (%read-patches)
  (let ([files (git-mode:region-values 'file)] [root (%root)])
    (if (pair? files)
        (map (lambda (f) (string-append root f)) files)
        (let ([at (%file-at-point)])
          (list (ask:file-name (if at (string-append "Apply patch (" at "): ") "Apply patch: ") root at))))))

(commands:define-command (am [files (%read-patches)] [arguments (transient:arguments am-menu)])
  "Runs git am with ARGUMENTS on the patch FILES, the region's file rows or the one asked."
  (%check-strings 'git-patches:am (append files arguments))
  (%am! (append arguments (cons "--" files))))

(commands:define-command (am-maildir [path (ask:file-name "Apply mbox or Maildir: " (%root))] [arguments (transient:arguments am-menu)])
  "Runs git am with ARGUMENTS on the mbox or Maildir PATH."
  (%check-strings 'git-patches:am-maildir (cons path arguments))
  (%am! (append arguments (list path))))

(define (%check-applying who)
  (unless (%applying?)
    (error who "Not applying any patches")))

(commands:define-command (am-continue)
  "Runs git am --continue; refuses with unstaged changes in tracked files."
  (%check-applying 'git-patches:am-continue)
  (let ([repository (git-mode:current-repository)])
    (when (pair? (git:output-lines (git:query repository '("diff" "--name-only" "--ignore-submodules"))))
      (error 'git-patches:am-continue "Cannot continue due to unstaged changes"))
    (%am! '("--continue"))))

(commands:define-command (am-skip)
  "Runs git am --skip, leaving out the patch git stopped at."
  (%check-applying 'git-patches:am-skip)
  (%am! '("--skip")))

(commands:define-command (am-abort)
  "Runs git am --abort, asking nothing, which puts back the branch and the work tree as they were before git am."
  (%check-applying 'git-patches:am-abort)
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository (lambda () (git-mode:run repository '("am" "--abort"))))))

;;; Menus

(commands:define-command (show-menu) "Shows the patch menu." (git-mode:current-repository) (transient:show! menu))

(commands:define-command (show-create-menu) "Shows the menu that makes patch files." (git-mode:current-repository) (transient:show! create-menu))

(commands:define-command (show-apply-menu) "Shows the menu that applies a patch file." (git-mode:current-repository) (transient:show! apply-menu))

(commands:define-command (show-am-menu) "Shows the menu that applies mailed patches." (git-mode:current-repository) (transient:show! am-menu))

(transient:add! menu "Actions"
  (transient:command "c" "Create patches" show-create-menu)
  (transient:command "w" "Apply patches" show-am-menu)
  (transient:command "a" "Apply plain patch" show-apply-menu)
  (transient:command "s" "Save diff as patch" save)
  (transient:command "r" "Request pull" request-pull))
(transient:add! create-menu "Mail arguments"
  (transient:at-level 6 (transient:valued-switch "C-m C-r" "In reply to" "--in-reply-to=" (lambda (q) (ask:line q))))
  (transient:at-level 6 (transient:valued-switch "C-m s" "Thread style" "--thread="
                          (%read-choice "Thread style " (list (ask:option "d" "deep" "deep") (ask:option "s" "shallow" "shallow")))))
  (transient:at-level 6 (transient:valued-switch "C-m C-f" "From" "--from=" %read-person))
  (transient:at-level 6 (transient:valued-switch "C-m C-t" "To" "--to=" %read-person))
  (transient:at-level 6 (transient:valued-switch "C-m C-c" "CC" "--cc=" %read-person)))
(transient:add! create-menu "Patch arguments"
  (transient:valued-switch "C-m b" "Insert base commit" "--base="
    (lambda (q)
      (let ([answer (ask:line-with-candidates q (cons "auto" (git:output-lines (git:query (git-mode:current-repository)
                                                                                  '("for-each-ref" "--format=%(refname:short)" "refs/heads" "refs/remotes" "refs/tags"))))
                                              "auto")])
        (if (string=? answer "") "auto" answer))))
  (transient:valued-switch "C-m v" "Reroll count" "--reroll-count=" (lambda (q) (number->string (ask:number q))))
  (transient:at-level 5 (transient:valued-switch "C-m d i" "Insert interdiff" "--interdiff=" %read-revision))
  (transient:valued-switch "C-m d r" "Insert range-diff" "--range-diff=" %read-revision)
  (transient:valued-switch "C-m p" "Subject Prefix" "--subject-prefix=" (lambda (q) (ask:line q)))
  (transient:switch "C-m r" "RFC subject prefix" "--rfc")
  (transient:switch "C-m l" "Add cover letter" "--cover-letter")
  (transient:at-level 5 (transient:valued-switch "C-m D" "Use branch description" "--cover-from-description="
                          (%read-choice "Use description as "
                                        (list (ask:option "m" "message" "message") (ask:option "s" "subject" "subject")
                                              (ask:option "a" "auto" "auto") (ask:option "n" "nothing" "none")))))
  (transient:at-level 5 (transient:valued-switch "C-m n" "Insert commentary from notes" "--notes=" (lambda (question) (git-mode:read-notes-ref "Insert commentary from notes"))))
  (transient:valued-switch "C-m o" "Output directory" "--output-directory=" %read-folder))
(transient:add! create-menu "Diff arguments"
  (transient:valued-switch "- U" "Context lines" "-U" (lambda (q) (number->string (ask:number "Context lines: "))))
  (transient:switch "- M" "Detect renames" "--find-renames")
  (transient:switch "- C" "Detect copies" "--find-copies")
  (transient:valued-switch "- A" "Diff algorithm" "--diff-algorithm="
    (lambda (q) (ask:line-with-candidates "Diff algorithm: " '("default" "myers" "minimal" "patience" "histogram"))))
  (transient:valued-switch "- -" "Limit to files" "-- " (lambda (q) (ask:line "Limit to file,s: ")))
  (transient:at-level 7 (transient:switch "- b" "Ignore whitespace changes" "--ignore-space-change"))
  (transient:at-level 7 (transient:switch "- w" "Ignore all whitespace" "--ignore-all-space")))
(transient:add! create-menu "Actions" (transient:command "c" "Create patches" create))
(transient:add! apply-menu "Arguments"
  (transient:switch "- i" "Also apply to index" "--index")
  (transient:switch "- c" "Only apply to index" "--cached")
  (transient:switch "- 3" "Fall back on 3way merge" "--3way"))
(transient:add! apply-menu "Actions" (transient:command "a" "Apply patch" apply-patch))
(transient:add! am-menu "Arguments"
  (transient:shown-if %not-applying? (transient:switch "- 3" "Fall back on 3way merge" "--3way"))
  (transient:shown-if %not-applying? (transient:valued-switch "- p" "Remove leading slashes from paths" "-p"
                                       (lambda (q) (number->string (ask:number "Remove leading slashes from paths: ")))))
  (transient:shown-if %not-applying? (transient:switch "- c" "Remove text before scissors line" "--scissors"))
  (transient:shown-if %not-applying? (transient:switch "- k" "Inhibit removal of email cruft" "--keep"))
  (transient:shown-if %not-applying? (transient:switch "- b" "Limit removal of email cruft" "--keep-non-patch"))
  (transient:shown-if %not-applying? (transient:switch "- d" "Use author date as committer date" "--committer-date-is-author-date"))
  (transient:shown-if %not-applying? (transient:switch "- t" "Use current time as author date" "--ignore-date"))
  (transient:shown-if %not-applying? (transient:at-level 5 (transient:valued-switch "- S" "Sign using gpg" "--gpg-sign=" (lambda (q) (ask:line q)))))
  (transient:shown-if %not-applying? (transient:at-level 6 (transient:switch "+ s" "Add Signed-off-by trailer" "--signoff"))))
(transient:add-computed! am-menu "Apply"
  (lambda ()
    (if (%applying?)
        '()
        (list (transient:command "m" "maildir" am-maildir) (transient:command "w" "patches" am) (transient:command "a" "plain patch" show-apply-menu)))))
(transient:add-computed! am-menu "Actions"
  (lambda ()
    (if (%applying?)
        (list (transient:command "w" "Continue" am-continue) (transient:command "s" "Skip" am-skip) (transient:command "a" "Abort" am-abort))
        '())))
(transient:add! git-mode:dispatch-menu #f
  (transient:command "w" "Apply patches" show-am-menu)
  (transient:command "W" "Format patches" show-menu))
(keys:bind! git-mode:keymap "W" show-menu)
(keys:bind! git-mode:keymap "w" show-am-menu)

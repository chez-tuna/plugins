#!tuna
(import (git) (git-mode) (git-diff) (with-editor) (transient) (ask) (buffers) (keys) (commands) (ui) (hooks))

(define %self (current-owner))

(transient:define-menu menu "Writing, removing, merging and pruning notes on commits, and the refs notes are kept in." (title "Notes"))

(define (%prefixed ref) (if (and (fx>= (string-length ref) 5) (string=? (substring ref 0 5) "refs/")) ref (string-append "refs/notes/" ref)))

(define (%short ref)
  (if (and (fx> (string-length ref) 11) (string=? (substring ref 0 11) "refs/notes/")) (substring ref 11 (string-length ref)) ref))

(define (%ref-names repository) (map %short (git:notes-refs repository)))

(define (%trimmed s)
  (let loop ([start 0] [end (string-length s)])
    (cond
      [(and (fx< start end) (char-whitespace? (string-ref s start))) (loop (fx+ start 1) end)]
      [(and (fx< start end) (char-whitespace? (string-ref s (fx- end 1)))) (loop start (fx- end 1))]
      [else (substring s start end)])))

;; As a comma-separated answer in Emacs, blanks around each comma are
;; part of the separator.
(define (%split-commas s)
  (let loop ([i 0] [start 0] [acc '()])
    (define (with-piece) (let ([piece (%trimmed (substring s start i))]) (if (string=? piece "") acc (cons piece acc))))
    (cond
      [(fx= i (string-length s)) (reverse (with-piece))]
      [(char=? (string-ref s i) #\,) (loop (fx+ i 1) (fx+ i 1) (with-piece))]
      [else (loop (fx+ i 1) start acc)])))

(define (%lines s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%joined items separator)
  (fold-left (lambda (acc v) (if (string=? acc "") v (string-append acc separator v))) "" items))

;;; The settings c, d, C and D show; a menu draws at once, so they are
;;; read in a task when it shows and after each change.

(define-record-type %variable
  (sealed #t)
  (fields scope-argument scope-name key))

(define %local-notes-ref (make-%variable "--local" "local" "core.notesRef"))

(define %local-display-refs (make-%variable "--local" "local" "notes.displayRef"))

(define %global-notes-ref (make-%variable "--global" "global" "core.notesRef"))

(define %global-display-refs (make-%variable "--global" "global" "notes.displayRef"))

(define-record-type %settings
  (sealed #t)
  (fields root values))

(define %read #f)

(define (%values repository variable)
  (guard (c [(git:failed-condition? c) '()])
    (git:output-lines (git:query repository (list "config" (%variable-scope-argument variable) "--get-all" (%variable-key variable))))))

(define (%read-settings! repository)
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (set! %read
            (make-%settings (git:repository-root repository)
                            (map (lambda (v) (cons v (%values repository v)))
                                 (list %local-notes-ref %local-display-refs %global-notes-ref %global-display-refs)))))))))

(define (%setting variable)
  (let ([r (git-mode:find-current-repository)])
    (and %read r (string=? (%settings-root %read) (git:repository-root r))
         (let ([entry (assq variable (%settings-values %read))]) (and entry (cdr entry))))))

(define (%description variable)
  (lambda ()
    (let ([set (%setting variable)])
      (string-append (%variable-key variable) " " (cond [(not set) "…"] [(null? set) "unset"] [else (%joined set ", ")])))))

(define (%question variable) (string-append "Set " (%variable-scope-name variable) " " (%variable-key variable)))

;; As Magit's magit--git-variable in a menu, a set value's key unsets it
;; without a word, where an unset one is asked.
(define (%set-ref! variable)
  (let* ([repository (git-mode:current-repository)] [current (%values repository variable)])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (git:run repository
          (append (list "config" (%variable-scope-argument variable))
                  (if (pair? current)
                      (list "--unset-all" (%variable-key variable))
                      (list (%variable-key variable) (git-mode:read-notes-ref (%question variable))))))))
    (%read-settings! repository)))

(define (%set-refs! variable)
  (let* ([repository (git-mode:current-repository)] [scope (%variable-scope-argument variable)] [key (%variable-key variable)]
         [answer (ask:line-with-candidates (string-append (%question variable) ": ") (%ref-names repository)
                                           (%joined (map %short (%values repository variable)) ","))]
         [refs (map %prefixed (%split-commas answer))])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (unless (null? (%values repository variable))
          (git:run repository (list "config" scope "--unset-all" key)))
        (for-each (lambda (ref) (git:run repository (list "config" scope "--add" key ref))) refs)))
    (%read-settings! repository)))

(commands:define-command (set-notes-ref) "Unsets the repository's core.notesRef, or asks a notes ref and sets it." (%set-ref! %local-notes-ref))

(commands:define-command (set-display-refs) "Asks the notes refs the repository's notes.displayRef holds, separated by commas, and sets them." (%set-refs! %local-display-refs))

(commands:define-command (set-global-notes-ref) "Unsets the global core.notesRef, or asks a notes ref and sets it." (%set-ref! %global-notes-ref))

(commands:define-command (set-global-display-refs) "Asks the notes refs the global notes.displayRef holds, separated by commas, and sets them." (%set-refs! %global-display-refs))

;;; Commands

;; As Magit's magit-notes-merging-p, read from the git folder with no
;; process, as the menu draws from it.
(define (%merging?)
  (let ([r (git-mode:find-current-repository)])
    (and r
         (let ([folder (string-append (git:repository-git-folder r) "NOTES_MERGE_WORKTREE")])
           (and (file-directory? folder)
                (exists (lambda (f) (not (char=? (string-ref f 0) #\.))) (directory-list folder)))))))

(define (%not-merging?) (not (%merging?)))

(define (%ref-argument arguments)
  (let ([ref (transient:argument-value arguments "--ref=")]) (if ref (list (string-append "--ref=" ref)) '())))

(define (%check-strings who items)
  (unless (and (list? items) (for-all string? items))
    (assertion-violation who "not a list of strings" items)))

(define (%start! arguments)
  (git-mode:start (git-mode:current-repository) (cons "notes" arguments) (lambda (command) (void)) (with-editor:environment "GIT_EDITOR"))
  (void))

(define (%read-commit prompt)
  (git-mode:read-branch-or-commit prompt (git-mode:value-at-point '(stash))))

(commands:define-command (edit [commit (%read-commit "Edit notes")] [arguments (transient:arguments menu)])
  "Runs git notes edit on COMMIT, the note opening as a message buffer; with --ref=REF in ARGUMENTS, the note in that ref."
  (%check-strings 'git-notes:edit (cons commit arguments))
  (%start! (append (%ref-argument arguments) (list "edit" commit))))

(commands:define-command (remove [commit (%read-commit "Remove notes")] [arguments (transient:arguments menu)])
  "Runs git notes remove on COMMIT, asking nothing more; with --ref=REF in ARGUMENTS, the note in that ref."
  (%check-strings 'git-notes:remove (cons commit arguments))
  (%start! (append (%ref-argument arguments) (list "remove" commit))))

;; As Magit's magit-read-string-ns.
(define (%read-reference prompt)
  (let ([answer (%trimmed (ask:line prompt))])
    (cond
      [(string=? answer "") (error 'git-notes:merge "Need non-empty input")]
      [(exists char-whitespace? (string->list answer)) (error 'git-notes:merge "Input contains whitespace")]
      [else answer])))

(commands:define-command (merge [ref (%read-reference "Merge reference: ")] [arguments (transient:arguments menu)])
  "Runs git notes merge of REF into the current notes ref, with the menu's --strategy= when set."
  (%check-strings 'git-notes:merge (cons ref arguments))
  (let ([strategy (transient:argument-value arguments "--strategy=")])
    (%start! (append '("merge") (if strategy (list (string-append "--strategy=" strategy)) '()) (list ref)))))

(commands:define-command (commit-merge) "Runs git notes merge --commit, ending a notes merge." (%start! '("merge" "--commit")))

(commands:define-command (abort-merge) "Runs git notes merge --abort." (%start! '("merge" "--abort")))

(commands:define-command (prune [arguments (transient:arguments menu)])
  "Runs git notes prune, removing notes of commits nothing reaches; with --dry-run, shows the command log first."
  (let ([dry-run? (and (member "--dry-run" arguments) #t)])
    (when dry-run?
      (git-mode:show-commands))
    (%start! (if dry-run? '("prune" "--dry-run") '("prune")))))

(commands:define-command (show-menu)
  "Shows the notes menu."
  (let ([repository (git-mode:current-repository)])
    (set! %read #f)
    (transient:show! menu)
    (%read-settings! repository)))

;;; In a commit buffer

;; git config -z writes each key, a newline and its value, then a NUL; a
;; key is written in lower case, and the last core.notesRef counts.
(define (%notes-settings text)
  (let loop ([items (let split ([i 0] [start 0] [acc '()])
                      (cond
                        [(fx= i (string-length text)) (reverse acc)]
                        [(char=? (string-ref text i) #\nul) (split (fx+ i 1) (fx+ i 1) (cons (substring text start i) acc))]
                        [else (split (fx+ i 1) start acc)]))]
             [notes-ref #f] [display-refs '()])
    (if (null? items)
        (values notes-ref (reverse display-refs))
        (let* ([item (car items)]
               [newline (let find ([i 0]) (cond [(fx= i (string-length item)) #f] [(char=? (string-ref item i) #\newline) i] [else (find (fx+ i 1))]))]
               [key (if newline (substring item 0 newline) item)]
               [value (if newline (substring item (fx+ newline 1) (string-length item)) "")])
          (if (string=? key "core.notesref")
              (loop (cdr items) value display-refs)
              (loop (cdr items) notes-ref (cons value display-refs)))))))

;; As Magit's magit-insert-revision-notes.
(define (revision-notes repository reads)
  (let*-values ([(revision) (git-diff:commit-reads-name reads)]
                [(status settings) (git:try-query repository '("config" "-z" "--get-regexp" "^(core\\.notesref|notes\\.displayref)$"))]
                [(notes-ref display-refs) (if (eqv? status 0) (%notes-settings (utf8->string settings)) (values #f '()))])
    (let* ([default (or notes-ref "refs/notes/commits")]
           [refs (git:output-lines (git:query repository (append '("for-each-ref" "--format=%(refname)") (list default) display-refs)))])
      (apply append
        (map (lambda (ref)
               (let ([lines (guard (c [(git:failed-condition? c) '()])
                              (let trim ([ls (reverse (%lines (utf8->string (git:query repository (list "notes" (string-append "--ref=" ref) "show" revision)))))])
                                (if (and (pair? ls) (string=? (car ls) "")) (trim (cdr ls)) (reverse ls))))])
                 (if (null? lines)
                     '()
                     (list (apply ui:section `((type . notes) (value . ,ref) (hidden . ,(not (string=? ref default))))
                                  (string-append (car lines) " (" (%short ref) ")")
                                  (append (cdr lines) '("")))))))
             refs)))))

(transient:add-computed! menu "Configure local settings"
  (lambda ()
    (append (if (%merging?) '() (list (transient:staying-command "c" (%description %local-notes-ref) set-notes-ref)))
            (list (transient:staying-command "d" (%description %local-display-refs) set-display-refs)))))
(transient:add! menu "Configure global settings"
  (transient:staying-command "C" (%description %global-notes-ref) set-global-notes-ref)
  (transient:staying-command "D" (%description %global-display-refs) set-global-display-refs))
(transient:add! menu "Arguments for prune"
  (transient:shown-if %not-merging? (transient:switch "- n" "Dry run" "--dry-run")))
(transient:add! menu "Arguments for edit and remove"
  (transient:shown-if %not-merging? (transient:valued-switch "- r" "Manipulate ref" "--ref=" (lambda (question) (git-mode:read-notes-ref "Manipulate ref")))))
(transient:add! menu "Arguments for merge"
  (transient:shown-if %not-merging?
    (transient:valued-switch "- s" "Merge strategy" "--strategy="
      (lambda (question)
        (ask:choice question (map (lambda (s) (cons s s)) '("manual" "ours" "theirs" "union" "cat_sort_uniq")))))))
(transient:add! menu "Actions"
  (transient:shown-if %not-merging? (transient:command "T" "Edit" edit))
  (transient:shown-if %not-merging? (transient:command "r" "Remove" remove))
  (transient:shown-if %not-merging? (transient:command "m" "Merge" merge))
  (transient:shown-if %not-merging? (transient:command "p" "Prune" prune)))
(transient:add-computed! menu "Actions"
  (lambda ()
    (if (%merging?)
        (list (transient:command "c" "Commit merge" commit-merge) (transient:command "a" "Abort merge" abort-merge))
        '())))
(transient:add! git-mode:dispatch-menu #f (transient:command "T" "Note" show-menu))
(keys:bind! git-mode:keymap "T" show-menu)
(hooks:add! git-diff:revision-sections revision-notes 40)

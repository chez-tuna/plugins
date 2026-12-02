#!tuna
(import (git) (git-mode) (git-status) (git-remotes) (dired) (files) (transient) (ask) (buffers) (document) (layout) (keys)
        (commands) (modes) (ui) (faces) (hooks) (options) (tables))

(options:define-option offer-trash-gitdirs? #f boolean?
  "Whether git-submodules:remove offers to remove the modules' git folders without C-u.")

(options:define-option fetch-arguments '("--verbose" "--jobs=4") (lambda (v) (and (list? v) (for-all string? v)))
  "The arguments git-submodules:fetch adds to git fetch --recurse-submodules, and its menu starts with.")

(hooks:define-hook sections "Procedures of the repository, each returning a list of section datums, drawn inside Modules.")

(define (%root) (git:repository-root (git-mode:current-repository)))

(define (%module-folder repository module) (string-append (git:repository-root repository) module "/"))

(define (%populated? repository module) (file-exists? (string-append (%module-folder repository module) ".git")))

(define (%module-repository repository module) (git:find-repository (%module-folder repository module)))

(define (%starts? s prefix) (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (%without-slash path)
  (if (and (fx> (string-length path) 1) (char=? (string-ref path (fx- (string-length path) 1)) #\/))
      (substring path 0 (fx- (string-length path) 1))
      path))

(transient:define-menu menu "Adding, populating, updating and removing a repository's submodules." (title "Submodule"))

(define (%filtered arguments allowed) (filter (lambda (a) (member a allowed)) arguments))

(define (%module-at-point predicate)
  (let ([m (git-mode:value-at-point '(module))])
    (and m (or (not predicate) (predicate m)) m)))

(define (%read-module question predicate)
  (let* ([repository (git-mode:current-repository)]
         [modules (filter (lambda (m) (or (not predicate) (predicate m))) (git:modules repository))]
         [default (%module-at-point predicate)])
    (when (and (null? modules) (not default))
      (error 'git-submodules "Nothing selected"))
    (ask:choice (git-mode:question question default)
                (map (lambda (m) (cons m m)) (if default (cons default (remp (lambda (m) (string=? m default)) modules)) modules)))))

;; As Magit's magit-module-confirm, several modules are asked about in a
;; question no option skips.
(define (%confirm-modules verb predicate)
  (let* ([repository (git-mode:current-repository)] [all? (commands:prefix-argument)]
         [applies? (lambda (m) (or (not predicate) (predicate repository m)))]
         [modules (if all?
                      (let ([ms (filter applies? (git:modules repository))])
                        (when (null? ms) (error 'git-submodules "No modules available"))
                        ms)
                      (let ([selected (git-mode:region-values 'module)])
                        (if (null? selected)
                            '()
                            (let ([ms (filter applies? selected)])
                              (when (null? ms) (error 'git-submodules "No modules selected"))
                              ms))))])
    (if (or all? (fx> (length modules) 1))
        (if (ask:y-or-n? (if (null? (cdr modules))
                             (string-append verb " module " (car modules) "? ")
                             (git-mode:question-with-items modules (format "~a ~a modules? " verb (length modules)))))
            modules
            (error 'git-submodules "Abort"))
        (list (%read-module (string-append verb " module") (and predicate (lambda (m) (predicate repository m))))))))

(define (%not-populated? repository module) (not (%populated? repository module)))

(define (%start! arguments)
  (git-mode:start (git-mode:current-repository) arguments (lambda (command) (void)))
  (void))

(commands:define-command (register [modules (%confirm-modules "Register" %not-populated?)])
  "Registers MODULES in the repository's configuration, with git submodule init."
  (%start! (append '("submodule" "init" "--") modules)))

(commands:define-command (populate [modules (%confirm-modules "Populate" %not-populated?)] [arguments (transient:arguments menu)])
  "Checks MODULES out at their recorded commits, with git submodule update --init."
  (%start! (append '("submodule" "update" "--init") (%filtered arguments '("--recursive")) '("--") modules)))

(commands:define-command (update [modules (%confirm-modules "Update" %populated?)] [arguments (transient:arguments menu)])
  "Checks out the recorded commits of MODULES, with git submodule update and the menu's arguments."
  (%start! (append '("submodule" "update")
                   (%filtered arguments '("--force" "--remote" "--recursive" "--checkout" "--rebase" "--merge" "--no-fetch"))
                   '("--") modules)))

(commands:define-command (synchronize [modules (%confirm-modules "Synchronize" %populated?)] [arguments (transient:arguments menu)])
  "Copies MODULES' URLs from .gitmodules to the configuration, with git submodule sync."
  (%start! (append '("submodule" "sync") (%filtered arguments '("--recursive")) '("--") modules)))

(commands:define-command (unpopulate [modules (%confirm-modules "Unpopulate" #f)] [arguments (transient:arguments menu)])
  "Removes MODULES' working folders, with git submodule deinit."
  (%start! (append '("submodule" "deinit") (%filtered arguments '("--force")) '("--") modules)))

(define (%url-name url)
  (let* ([end (if (and (fx>= (string-length url) 4) (string=? ".git" (substring url (fx- (string-length url) 4) (string-length url))))
                  (fx- (string-length url) 4)
                  (string-length url))]
         [start (let find ([i end]) (if (and (fx> i 0) (not (memv (string-ref url (fx- i 1)) '(#\. #\/)))) (find (fx- i 1)) i))])
    (substring url start end)))

(define (%relative-to-root path root)
  (let ([path (%without-slash path)] [top (%without-slash root)])
    (if (%starts? path (string-append top "/")) (substring path (fx+ (string-length top) 1) (string-length path)) path)))

(define (%module-names repository)
  (let ([out (guard (c [(git:failed-condition? c) #vu8()])
               (git:query repository (list "config" "--list" "-f" (string-append (git:repository-root repository) ".gitmodules"))))])
    (fold-right
      (lambda (line acc)
        (let ([eq (let find ([i 0]) (cond [(fx= i (string-length line)) #f] [(char=? (string-ref line i) #\=) i] [else (find (fx+ i 1))]))])
          (if eq
              (let ([key (substring line 0 eq)])
                (if (and (%starts? key "submodule.") (fx> (string-length key) 15)
                         (string=? ".path" (substring key (fx- (string-length key) 5) (string-length key))))
                    (cons (cons (substring line (fx+ eq 1) (string-length line)) (substring key 10 (fx- (string-length key) 5))) acc)
                    acc))
              acc)))
      '() (git:output-lines out))))

(define (%gitmodules-name repository path)
  (let ([entry (assoc path (%module-names repository))]) (and entry (cdr entry))))

(define (%read-add)
  (let* ([repository (git-mode:current-repository)] [root (git:repository-root repository)]
         [url (git-mode:read-word "Add submodule (remote url)")]
         [path (%relative-to-root (files:expanded-path (ask:file-name "Add submodules at path: " root (%url-name url))
                                                       (%without-slash root))
                                  root)]
         [default (or (%gitmodules-name repository path) path)]
         [name (git-mode:read-word "Submodule name" default)])
    (values url path name (%filtered (transient:arguments menu) '("--force")))))

(define (%delete-folder! path)
  (if (files:delete-by-moving-to-trash?) (files:move-to-trash path) (files:delete-file path)))

(define (%two n) (if (< n 10) (string-append "0" (number->string n)) (number->string n)))

(define (%timestamp)
  (let ([d (current-date)])
    (string-append (number->string (date-year d)) "-" (%two (date-month d)) "-" (%two (date-day d)) "-"
                   (%two (date-hour d)) ":" (%two (date-minute d)) ":" (%two (date-second d)))))

;; As Magit's magit-submodule--maybe-reuse-gitdir: a module removed
;; before leaves its git folder, which git submodule add would refuse.
(define (%reuse-gitdir! repository name path)
  (let ([gitdir (string-append (git:repository-git-folder repository) "modules/" name)]
        [worktree (string-append (git:repository-root repository) path)])
    (when (and (file-exists? gitdir) (not (file-exists? worktree)))
      (case (ask:multiple-choice (string-append gitdir " already exists. ")
                                 (list (ask:option "u" "use it and create the working tree" 'use)
                                       (ask:option "r" "rename it and clone again" 'rename)
                                       (ask:option "t" "trash it and clone again" 'trash)))
        [(use)
         (files:make-folder worktree)
         (call-with-output-file (string-append worktree "/.git")
           (lambda (p) (put-string p (string-append "gitdir: " (%relative-from gitdir worktree) "\n"))))
         (git-mode:run (git:find-repository worktree) '("reset" "--hard" "HEAD" "--"))]
        [(rename) (files:rename-file gitdir (string-append gitdir "-" (%timestamp)))]
        [else (%delete-folder! gitdir)]))))

(define (%components path)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length path)) (reverse (if (fx< start i) (cons (substring path start i) acc) acc))]
      [(char=? (string-ref path i) #\/) (loop (fx+ i 1) (fx+ i 1) (if (fx< start i) (cons (substring path start i) acc) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%relative-from path folder)
  (let loop ([ps (%components path)] [fs (%components folder)])
    (if (and (pair? ps) (pair? fs) (string=? (car ps) (car fs)))
        (loop (cdr ps) (cdr fs))
        (let ([parts (append (map (lambda (f) "..") fs) ps)])
          (if (null? parts) "." (fold-left (lambda (acc p) (if (string=? acc "") p (string-append acc "/" p))) "" parts))))))

(commands:define-command (add [(url path name arguments) (%read-add)])
  "Adds the repository at URL as module NAME at PATH, with git submodule add, then moves its git folder into the repository's."
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (%reuse-gitdir! repository name path)
        (git-mode:start repository (append '("submodule" "add" "--name") (list name) arguments (list "--" url path))
          (lambda (command)
            (when (eqv? (git:command-exit command) 0)
              (git-mode:continue repository
                (lambda () (git-mode:run repository (list "submodule" "absorbgitdirs" path)))))))))))

(define (%read-remove)
  (let ([selected (git-mode:region-values 'module)])
    (values (if (fx> (length selected) 1)
                (begin
                  (git-mode:confirm (git-mode:confirmation remove-modules)
                                    (git-mode:question-with-items selected (format "Remove ~a modules? " (length selected))))
                  selected)
                (list (%read-module "Remove module" #f)))
            (%filtered (transient:arguments menu) '("--force"))
            (commands:prefix-argument))))

(define (%modified? repository module)
  (let ([folder (%module-folder repository module)])
    (and (file-directory? folder) (pair? (directory-list folder))
         (let ([r (git:find-repository folder)])
           (and r (pair? (git:status-entries (git:status r))))))))

(define (%confirmed-items? action items singular plural-format)
  (or (and (memq action (git-mode:no-confirm)) #t)
      (ask:y-or-n? (if (null? (cdr items))
                       (string-append singular " " (car items) "? ")
                       (git-mode:question-with-items items (string-append (format plural-format (length items)) "? "))))))

;; A git folder bears its module's name, which differs from the path
;; after git mv or add --name, and only .gitmodules names a module that
;; is not checked out; a module it does not name keeps its git folder,
;; since the folder its path spells may be another module's.
(define (%trash-gitdirs! repository modules names)
  (let-values ([(named unnamed) (partition (lambda (m) (assoc m names)) modules)])
    (for-each (lambda (m) (ask:message (string-append "Leaving the git folder of module " m ": .gitmodules names no module at its path")))
              unnamed)
    (for-each (lambda (m)
                (let ([gitdir (string-append (git:repository-git-folder repository) "modules/" (cdr (assoc m names)))])
                  (when (file-exists? gitdir)
                    (%delete-folder! gitdir))))
              named)))

(commands:define-command (remove [(modules arguments trash-gitdirs?) (%read-remove)])
  "Removes MODULES: their git folders move into the repository's, then git submodule deinit and git rm; a module with changes is left out unless --force; with C-u, or git-submodules:offer-trash-gitdirs?, offers to remove their git folders too."
  (let* ([repository (git-mode:current-repository)]
         [modified (filter (lambda (m) (%modified? repository m)) modules)]
         [force? (member "--force" arguments)])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (let ([modules
               (cond
                 [(null? modified) modules]
                 [(and force? (%confirmed-items? (git-mode:confirmation remove-dirty-modules) modified "Remove dirty module" "Remove ~a dirty modules"))
                  (for-each (lambda (m) (git-mode:run (%module-repository repository m) '("stash" "push" "-m" "backup before removal of this module")))
                            modified)
                  modules]
                 [else
                  (unless force?
                    (ask:message (if (null? (cdr modified))
                                     (string-append "Omitting module " (car modified) ", it has uncommitted changes")
                                     (format "Omitting ~a modules with uncommitted changes: ~a" (length modified)
                                             (fold-left (lambda (acc m) (if (string=? acc "") m (string-append acc ", " m))) "" modified)))))
                  (remp (lambda (m) (member m modified)) modules)])])
          (unless (null? modules)
            (let ([names (and (or trash-gitdirs? (offer-trash-gitdirs?)) (%module-names repository))])
              (git-mode:run repository (append '("submodule" "absorbgitdirs" "--") modules))
              (git-mode:run repository (append '("submodule" "deinit") arguments '("--") modules))
              (git-mode:run repository (append '("rm") arguments '("--") modules))
              (when (and names (%confirmed-items? (git-mode:confirmation trash-module-gitdirs) modules "Trash gitdir of module" "Trash gitdirs of ~a modules"))
                (%trash-gitdirs! repository modules names)))))))))

(define (%visit-module! repository module other-view?)
  (let ([r (%module-repository repository module)])
    (if other-view?
        (layout:call-with-overriding-action layout:display-in-other-view (lambda () (git-status:show r)))
        (git-status:show-in-selected-view r))))

(define (%read-visit)
  (values (or (git-mode:value-at-point '(module)) (%read-module "Visit module" #f))
          (and (commands:prefix-argument) #t)))

(commands:define-command (visit [(module other-view?) (%read-visit)])
  "Shows MODULE's status in the selected view, or another with OTHER-VIEW?; a module not checked out is offered to be first."
  (let ([repository (git-mode:current-repository)] [folder (%module-folder (git-mode:current-repository) module)])
    (cond
      [(%populated? repository module) (%visit-module! repository module other-view?)]
      [(ask:y-or-n? (string-append "Initialize submodule '" module "' first? "))
       (git-mode:start repository (list "submodule" "update" "--init" "--" module)
         (lambda (command)
           (when (eqv? (git:command-exit command) 0)
             (git-mode:continue repository (lambda () (%visit-module! repository module other-view?))))))]
      [(file-exists? folder)
       (if other-view?
           (dired:jump-to-file (%without-slash folder) #t)
           (dired:jump-to-file (%without-slash folder) #f))])))

;;; The module list

(define-record-type (%column column column?)
  (sealed #t)
  (fields title width depth procedure)
  (protocol
    (lambda (new)
      (lambda (title width depth procedure)
        (unless (string? title) (assertion-violation 'git-submodules:column "not a string" title))
        (unless (and (fixnum? width) (fx> width 0)) (assertion-violation 'git-submodules:column "not a positive width" width))
        (unless (real? depth) (assertion-violation 'git-submodules:column "not a real number" depth))
        (unless (procedure? procedure) (assertion-violation 'git-submodules:column "not a procedure" procedure))
        (new title width depth procedure)))))

(define (%checked-column who c)
  (unless (column? c) (assertion-violation who "not a git-submodules:column" c))
  c)

(define (column-title c) (%column-title (%checked-column 'git-submodules:column-title c)))
(define (column-width c) (%column-width (%checked-column 'git-submodules:column-width c)))
(define (column-depth c) (%column-depth (%checked-column 'git-submodules:column-depth c)))
(define (column-procedure c) (%column-procedure (%checked-column 'git-submodules:column-procedure c)))

(tables:define-table list-columns
  "Column titles to the git-submodules:column records of the module list, drawn by depth; each procedure takes the module's repository and returns its cell's text or #f.")

(define (%line repository arguments)
  (guard (c [(git:failed-condition? c) #f])
    (let ([ls (git:output-lines (git:query repository arguments))]) (and (pair? ls) (car ls)))))

(define (%digit-start? s) (and (fx> (string-length s) 0) (char-numeric? (string-ref s 0))))

;; As Magit's magit-repolist-column-version, a version starting with a
;; digit is set off by a space, so numbers line up with names.
(define (%version repository)
  (let ([v (or (%line repository '("describe" "--tags" "--dirty"))
               (%line repository '("log" "-1" "--no-show-signature" "--format=%cd-g%h" "--date=format:%Y%m%d.%H%M")))])
    (and v (if (%digit-start? v) (string-append " " v) v))))

(define (%push-branch repository)
  (let* ([branch (git:head-branch repository)] [remote (and branch (git:push-remote repository branch))]
         [ref (and remote (string-append remote "/" branch))])
    (and ref (git:resolve-commit repository (string-append "refs/remotes/" ref)) ref)))

(define (%counts repository other)
  (let ([line (and other (%line repository (list "rev-list" "--count" "--left-right" (string-append "HEAD..." other))))])
    (and line
         (let ([tab (let find ([i 0]) (cond [(fx= i (string-length line)) #f] [(char=? (string-ref line i) #\tab) i] [else (find (fx+ i 1))]))])
           (and tab (cons (string->number (substring line 0 tab)) (string->number (substring line (fx+ tab 1) (string-length line)))))))))

(define (%count-text n width) (if (and (> n 9) (fx= width 1)) "+" (number->string n)))

(define (%upstream repository) (let ([b (git:head-branch repository)]) (and b (git:upstream repository b))))

(define (%count-column title depth read)
  (letrec ([c (column title 3 depth (lambda (repository) (let ([n (read repository)]) (and n (%count-text n (column-width (tables:ref list-columns title c)))))))])
    c))

(define (%default-columns)
  (list (column "Path" 25 10 (lambda (repository) #f))
        (column "Version" 25 20 %version)
        (column "Branch" 20 30 (lambda (repository) (git:head-branch repository)))
        (%count-column "B<P" 40 (lambda (r) (let ([c (%counts r (%push-branch r))]) (and c (cdr c)))))
        (%count-column "B<U" 50 (lambda (r) (let ([c (%counts r (%upstream r))]) (and c (cdr c)))))
        (%count-column "B>P" 60 (lambda (r) (let ([c (%counts r (%push-branch r))]) (and c (car c)))))
        (%count-column "B>U" 70 (lambda (r) (let ([c (%counts r (%upstream r))]) (and c (car c)))))
        (%count-column "S" 80 (lambda (r) (length (git:stashes r))))
        (%count-column "B" 90 (lambda (r) (length (git:branches r "refs/heads"))))))

(define (%columns) (list-sort (lambda (a b) (< (column-depth a) (column-depth b))) (map cdr (tables:entries list-columns))))

(define (%cell text width)
  (let ([n (string-length text)])
    (if (fx> n width)
        (string-append (substring text 0 (fx- width 1)) "…")
        (string-append text (make-string (fx- width n) #\space)))))

(define (%row cells widths)
  (let loop ([cells cells] [widths widths] [acc ""])
    (if (null? cells)
        acc
        (loop (cdr cells) (cdr widths) (string-append acc (if (string=? acc "") "" " ") (if (null? (cdr cells)) (car cells) (%cell (car cells) (car widths))))))))

(buffers:define-kind %list-header)

(ui:define-section-kind module-section)

(define (%refresh-list! b)
  (let* ([repository (buffers:with-buffer b (git-mode:repository))] [columns (%columns)] [widths (map column-width columns)]
         [modules (list-sort string<? (filter (lambda (m) (%populated? repository m)) (git:modules repository)))])
    (buffers:reconcile! b (document:token (buffers:document b) 0)
      (cons (%list-header '() (string-append (%row (map column-title columns) widths) "\n"))
            (map (lambda (m)
                   (let ([r (%module-repository repository m)])
                     (module-section `((type . module) (value . ,m))
                       (%row (map (lambda (c) (if (string=? (column-title c) "Path") m (or (and r ((column-procedure c) r)) ""))) columns) widths))))
                 modules)))))

(tables:define-table list-keymap "Keys in a module list.")

(hooks:define-hook list-mode-hook "Called in each module list as its mode is set.")

(modes:define-major-mode list-mode
  (parent git-mode:mode)
  (lighter "Modules")
  (keymap list-keymap)
  (hook list-mode-hook)
  (plugin-only #t))

(commands:define-command (list-modules)
  "Shows the repository's checked-out modules as a table, a row per module and a column per entry of git-submodules:list-columns."
  (let ([b (git-mode:buffer (git-mode:current-repository) "git-modules" list-mode %refresh-list!)])
    (ask:message "Listing submodules...")
    (git-mode:refresh-buffer b)
    (git-mode:show-buffer! b)
    (ask:message "Listing submodules...done")))

;;; Fetching

(transient:define-menu fetch-menu "Fetching a repository and its modules." (arguments fetch-arguments))

(commands:define-command (fetch [arguments (if (commands:prefix-argument) #f (transient:arguments fetch-menu))])
  "Fetches the repository and every checked-out module, with git fetch --recurse-submodules and ARGUMENTS; with C-u shows a menu of the arguments first."
  (if arguments
      (%start! (append '("fetch" "--recurse-submodules") arguments))
      (transient:show! fetch-menu)))

(commands:define-command (show-menu)
  "Shows the submodule menu."
  (git-mode:current-repository)
  (transient:show! menu))

;;; The status buffer's sections

(define (section repository status)
  (let ([modules (git:modules repository)])
    (if (null? modules)
        '()
        (list (apply ui:section '((type . modules) (value . #f) (hidden . #t)) (format "Modules (~a)" (length modules))
                     (apply append (map (lambda (entry) (entry repository)) (hooks:entries sections))))))))

;; As Magit's magit-insert-modules-overview.
(define (overview-section repository)
  (let ([modules (git:modules repository)])
    (if (null? modules)
        '()
        (let ([width (apply fxmax (map string-length modules))])
          (list (apply ui:section '((type . modules-overview) (value . #f) (hidden . #t)) (format "Modules overview (~a)" (length modules))
                       (append
                         (map (lambda (m)
                                (module-section `((type . module) (value . ,m))
                                  (cons (string-append m (make-string (fx- width (string-length m)) #\space) " ")
                                        (let ([r (and (%populated? repository m) (%module-repository repository m))])
                                          (if r
                                            (let* ([branch (git:head-branch r)] [described (%line r '("describe" "--tags"))])
                                              (list (if branch (git-mode:face-span "git-mode.branch-local" branch) (git-mode:face-span (symbol->string faces:warning) "(detached)"))
                                                    (make-string (fxmax 1 (fx- 26 (string-length (or branch "(detached)")))) #\space)
                                                    (if described
                                                        (git-mode:face-span "git-mode.tag" (if (%digit-start? described) (string-append " " described) described))
                                                        (git-mode:face-span "git-status.hash" (or (%line r '("log" "-1" "--format=%h")) "")))))
                                            (list "(unpopulated)"))))))
                              modules)
                         '(""))))))))

(define (%ignoring-submodules? repository)
  (or (git:config repository "diff.ignoreSubmodules")
      (exists (lambda (a) (%starts? a "--ignore-submodules")) (git:diff-arguments))))

(define (%logs-section type title range)
  (lambda (repository)
    (let ([items (if (%ignoring-submodules? repository)
                     '()
                     (fold-right
                       (lambda (m acc)
                         (let* ([r (and (%populated? repository m) (%module-repository repository m))]
                                [lines (if r
                                           (guard (c [(git:failed-condition? c) '()])
                                             (git:output-lines (git:query r (list "-c" "push.default=current" "log" "--oneline" range))))
                                           '())])
                           (if (null? lines)
                               acc
                               (cons (apply module-section `((type . module) (value . ,m) (hidden . #t)) (format "~a (~a)" m (length lines))
                                            (map (lambda (line)
                                                   (let ([space (let find ([i 0]) (cond [(fx= i (string-length line)) #f] [(char=? (string-ref line i) #\space) i] [else (find (fx+ i 1))]))])
                                                     (ui:section `((type . module-commit) (value . ,(if space (substring line 0 space) line)))
                                                                 (if space
                                                                     (list (git-mode:face-span "git-status.hash" (substring line 0 space)) (substring line space (string-length line)))
                                                                     line))))
                                                 lines))
                                     acc))))
                       '() (git:modules repository)))])
      (if (null? items)
          '()
          (list (apply ui:section `((type . ,type) (value . #f)) (format "~a (~a)" title (length items)) (append items '(""))))))))

(define unpulled-from-upstream-section (%logs-section 'modules-unpulled-from-upstream "Modules unpulled from @{upstream}" "HEAD..@{upstream}"))

(define unpulled-from-push-section (%logs-section 'modules-unpulled-from-pushremote "Modules unpulled from @{push}" "HEAD..@{push}"))

(define unmerged-into-upstream-section (%logs-section 'modules-unpushed-to-upstream "Modules unmerged into @{upstream}" "@{upstream}..HEAD"))

(define unpushed-to-push-section (%logs-section 'modules-unpushed-to-pushremote "Modules unpushed to @{push}" "@{push}..HEAD"))

(for-each (lambda (c) (tables:set! list-columns (column-title c) c)) (%default-columns))
(hooks:add! sections overview-section 10)
(hooks:add! sections unpulled-from-upstream-section 20)
(hooks:add! sections unpulled-from-push-section 30)
(hooks:add! sections unmerged-into-upstream-section 40)
(hooks:add! sections unpushed-to-push-section 50)
(transient:add! menu "Arguments"
  (transient:switch "- f" "Force" "--force")
  (transient:switch "- r" "Recursive" "--recursive")
  (transient:switch "- N" "Do not fetch" "--no-fetch")
  (transient:switch "- C" "Checkout tip" "--checkout")
  (transient:switch "- R" "Rebase onto tip" "--rebase")
  (transient:switch "- M" "Merge tip" "--merge")
  (transient:switch "- U" "Use upstream tip" "--remote"))
(transient:add! menu "One module actions"
  (transient:command "a" "Add            git submodule add [--force]" add)
  (transient:command "r" "Register       git submodule init" register)
  (transient:command "p" "Populate       git submodule update --init [--recursive]" populate)
  (transient:command "u" "Update         git submodule update [--force] [--no-fetch] [--remote] [--recursive] [--checkout|--rebase|--merge]" update)
  (transient:command "s" "Synchronize    git submodule sync [--recursive]" synchronize)
  (transient:command "d" "Unpopulate     git submodule deinit [--force]" unpopulate)
  (transient:command "k" "Remove" remove))
(transient:add! menu "Populated modules actions"
  (transient:command "l" "List modules" list-modules)
  (transient:command "f" "Fetch modules" fetch))
(transient:add! fetch-menu "Arguments"
  (transient:switch "- v" "verbose" "--verbose")
  (transient:valued-switch "- j" "number of jobs" "--jobs=" (lambda (q) (number->string (ask:number q)))))
(transient:add! fetch-menu "Action" (transient:command "m" "fetch modules" fetch))
(transient:add! git-remotes:fetch-menu "Fetch" (transient:command "m" "submodules" fetch))
(transient:add! git-mode:dispatch-menu #f (transient:command "o" "Submodule" show-menu))
(keys:bind! git-mode:keymap "o" show-menu)
(keys:remap! module-section-keys git-mode:visit-thing visit)
(keys:bind! module-section-keys "C-j" visit)
(keys:bind! module-section-keys "C-RET" visit)
(keys:bind! list-keymap "g" git-mode:refresh)

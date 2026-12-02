#!tuna
(import (git) (git-mode) (git-status) (git-branches) (dired) (files) (transient) (ask) (buffers) (ui) (keys) (commands)
        (options))

(define (%without-slash path)
  (if (and (fx> (string-length path) 1) (char=? (string-ref path (fx- (string-length path) 1)) #\/))
      (substring path 0 (fx- (string-length path) 1))
      path))

(define (%with-slash path)
  (if (and (fx> (string-length path) 0) (char=? (string-ref path (fx- (string-length path) 1)) #\/)) path (string-append path "/")))

(define (%last-name path)
  (let* ([p (%without-slash path)]
         [slash (let find ([i (fx- (string-length p) 1)]) (cond [(fx< i 0) #f] [(char=? (string-ref p i) #\/) i] [else (find (fx- i 1))]))])
    (if slash (substring p (fx+ slash 1) (string-length p)) p)))

(define (%parent path)
  (let* ([p (%without-slash path)]
         [slash (let find ([i (fx- (string-length p) 1)]) (cond [(fx< i 0) #f] [(char=? (string-ref p i) #\/) i] [else (find (fx- i 1))]))])
    (if slash (substring p 0 (fx+ slash 1)) "/")))

(define (%dashed s) (list->string (map (lambda (c) (if (char=? c #\/) #\- c)) (string->list s))))

;; As Magit's magit-read-worktree-directory-sibling.
(define (%read-sibling-folder question branch)
  (let* ([root (git:repository-root (git-mode:current-repository))] [name (%last-name root)]
         [prefix (let find ([i 0]) (cond [(fx= i (string-length name)) name] [(char=? (string-ref name i) #\_) (substring name 0 i)] [else (find (fx+ i 1))]))])
    (ask:file-name question (%parent root) (string-append prefix "_" (if branch (%dashed branch) "")))))

(options:define-option read-folder %read-sibling-folder procedure?
  "A procedure of a question and the branch to be checked out, or #f for a commit, that asks the new worktree's folder and returns it.")

(define (%read-folder revision branch)
  (files:expanded-path ((read-folder) (string-append "Checkout " revision " in new worktree: ") branch)
                       (%without-slash (git:repository-root (git-mode:current-repository)))))

(define (%local-branch? repository name) (and (git:resolve-commit repository (string-append "refs/heads/" name)) #t))

(define (%read-checkout)
  (let* ([repository (git-mode:current-repository)]
         [revision (git-mode:read-branch-or-commit "In new worktree; checkout" #f
                                                   (filter values (map git:worktree-branch (git:worktrees repository))))])
    (values (%read-folder revision (and (%local-branch? repository revision) revision)) revision)))

(define (%visit-folder! folder)
  (let ([repository (git:find-repository folder)])
    (unless repository
      (error 'git-worktrees:visit "Not inside a Git repository"))
    (if (string=? (git:repository-root repository) (git:repository-root (git-mode:current-repository)))
        (dired:jump-to-file (%without-slash (git:repository-root repository)) #f)
        (git-status:show-in-selected-view repository))))

(define (%add! repository arguments folder)
  (git-mode:call-with-failures-reported repository
    (lambda ()
      (git-mode:run repository arguments)
      (%visit-folder! folder))))

(commands:define-command (checkout [(folder revision) (%read-checkout)])
  "Checks REVISION out in a new worktree in FOLDER and shows its status."
  (%add! (git-mode:current-repository) (list "worktree" "add" folder revision) folder))

(define (%read-branch)
  (let* ([name+start (git-branches:read-new-branch "In new worktree; checkout new branch")] [name (car name+start)])
    (values (%read-folder name name) name (cadr name+start))))

(commands:define-command (branch [(folder branch start) (%read-branch)])
  "Makes BRANCH at START and checks it out in a new worktree in FOLDER, then shows its status."
  (%add! (git-mode:current-repository) (list "worktree" "add" "-b" branch folder start) folder))

(define (%paths repository) (map git:worktree-path (git:worktrees repository)))

(define (%choose question paths default)
  (when (and (null? paths) (not default))
    (error 'git-worktrees "Nothing selected"))
  (ask:choice (git-mode:question question default)
              (map (lambda (p) (cons p p)) (if default (cons default (remove default paths)) paths))))

(define (%worktree-at-point) (git-mode:value-at-point '(worktree)))

(define (%read-move)
  (let* ([repository (git-mode:current-repository)]
         [worktree (%choose "Move worktree" (cdr (%paths repository)) (%worktree-at-point))])
    (values worktree (files:expanded-path (ask:file-name "Move worktree to: ")))))

(define (%main? worktree) (file-directory? (string-append (%with-slash worktree) ".git")))

;; As Magit's magit-worktree-move and -delete, a status buffer whose
;; folder has gone gives way to one of a repository that is there.
(define (%replace-gone-status! gone place)
  (let ([b (buffers:current)])
    (when (and b (git-status:buffer? b)
               (string=? (git:repository-root (buffers:with-buffer b (git-mode:repository))) (%with-slash gone))
               (not (file-exists? gone)))
      (buffers:kill! b)
      (let ([repository (git:find-repository place)])
        (when repository
          (git-status:show-in-selected-view repository))))))

(commands:define-command (move [(worktree folder) (%read-move)])
  "Moves WORKTREE to FOLDER, or into FOLDER when it exists; the main worktree cannot move."
  (when (%main? worktree)
    (error 'git-worktrees:move "You may not move the main working tree"))
  (let ([repository (git-mode:current-repository)] [existed? (file-directory? folder)])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (git-mode:run repository (list "worktree" "move" (%without-slash worktree) folder))
        (%replace-gone-status! worktree (if existed? (string-append (%with-slash folder) (%last-name worktree)) folder))))))

(define (%read-delete)
  (%choose "Delete worktree" (cdr (%paths (git-mode:current-repository))) (%worktree-at-point)))

(define (%uncommitted? worktree)
  (let ([repository (git:find-repository worktree)])
    (and repository
         (or (pair? (git:status-entries (git:status repository)))
             (pair? (git:untracked repository (git:untracked-listing all)))))))

;; As Magit's magit-worktree-delete, a worktree with uncommitted changes is
;; asked about whatever git-mode:no-confirm holds.
(define (%confirm-delete! worktree)
  (let* ([trash? (files:delete-by-moving-to-trash?)] [dirty? (%uncommitted? worktree)]
         [question (string-append (if trash? "Trash" "Delete") " worktree \"" (%last-name worktree) "\""
                                  (if dirty? " despite uncommitted changes" "") "? ")])
    (if dirty?
        (unless (ask:y-or-n? question)
          (error 'git-worktrees:delete "Abort"))
        (git-mode:confirm (if trash? (git-mode:confirmation trash) (git-mode:confirmation delete)) question))
    trash?))

(commands:define-command (delete [worktree (%read-delete)])
  "Deletes WORKTREE, to the trash while files:delete-by-moving-to-trash? holds, then prunes the repository's worktrees; its branch stays."
  (when (%main? worktree)
    (error 'git-worktrees:delete (string-append "Deleting " worktree " would delete the shared .git directory")))
  (let* ([repository (git-mode:current-repository)] [primary (car (%paths repository))]
         [trash? (and (file-exists? worktree) (%confirm-delete! worktree))])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (when (file-exists? worktree)
          (if trash?
              (files:move-to-trash (%without-slash worktree))
              (git-mode:run repository (list "worktree" "remove" "--force" (%without-slash worktree)))))
        (if (file-exists? (git:repository-root repository))
            (git-mode:run repository '("worktree" "prune"))
            (let ([main (git:find-repository primary)])
              (git-mode:run main '("worktree" "prune"))
              (%replace-gone-status! (git:repository-root repository) primary)))))))

(define (%read-visit)
  (or (%worktree-at-point)
      (let ([root (git:repository-root (git-mode:current-repository))])
        (%choose "Show status for worktree" (remove root (%paths (git-mode:current-repository))) #f))))

(commands:define-command (visit [worktree (%read-visit)])
  "Shows WORKTREE's status in the selected view; the current worktree's own folder shows in its parent's listing."
  (%visit-folder! worktree))

(transient:define-menu menu "Making, moving, deleting and visiting a repository's worktrees." (title "Worktree"))

(commands:define-command (show-menu)
  "Shows the worktree menu."
  (git-mode:current-repository)
  (transient:show! menu))

;;; The status buffer's section

(ui:define-section-kind worktree-section)

(define (%components path)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length path)) (reverse (if (fx< start i) (cons (substring path start i) acc) acc))]
      [(char=? (string-ref path i) #\/) (loop (fx+ i 1) (fx+ i 1) (if (fx< start i) (cons (substring path start i) acc) acc))]
      [else (loop (fx+ i 1) start acc)])))

;; As Emacs's file-relative-name of a folder from another.
(define (%relative path from)
  (let loop ([ps (%components path)] [fs (%components from)])
    (if (and (pair? ps) (pair? fs) (string=? (car ps) (car fs)))
        (loop (cdr ps) (cdr fs))
        (let ([text (apply string-append (append (map (lambda (f) "../") fs) (map (lambda (p) (string-append p "/")) ps)))])
          (if (string=? text "") "./" text)))))

(define (%shown-path path root)
  (let ([relative (%relative path root)] [absolute (files:abbreviated-path path)])
    (if (or (fx> (string-length relative) (string-length absolute)) (string=? relative "./")) absolute relative)))

(define (%head w repository current)
  (cond
    [(git:worktree-branch w)
     => (lambda (b) (cons b (if (equal? b current) "git-mode.branch-current" "git-mode.branch-local")))]
    [(git:worktree-commit w)
     => (lambda (c)
          (cons (substring c 0 (fxmin 7 (string-length c)))
                (if (string=? (git:worktree-path w) (git:repository-root repository)) "git-mode.branch-current" "git-status.hash")))]
    [(git:worktree-bare? w) (cons "(bare)" #f)]
    [else (cons "" #f)]))

(define (section repository status)
  (let ([worktrees (git:worktrees repository)])
    (if (fx> (length worktrees) 1)
        (let* ([heads (map (lambda (w) (%head w repository (git:status-branch status))) worktrees)]
               [align (fx+ 1 (apply fxmax (map (lambda (h) (string-length (car h))) heads)))])
          (list (apply ui:section `((type . worktrees) (value . #f)) (format "Worktrees (~a)" (length worktrees))
                       (append
                         (map (lambda (w head)
                                (worktree-section `((type . worktree) (value . ,(git:worktree-path w)))
                                  (list (if (cdr head) (git-mode:face-span (cdr head) (car head)) (car head))
                                        (make-string (fx- align (string-length (car head))) #\space)
                                        (%shown-path (git:worktree-path w) (git:repository-root repository)))))
                              worktrees heads)
                         '("")))))
        '())))

(transient:add! menu "Create new"
  (transient:command "b" "worktree" checkout)
  (transient:command "c" "branch and worktree" branch))
(transient:add! menu "Commands"
  (transient:command "m" "Move worktree" move)
  (transient:command "k" "Delete worktree" delete)
  (transient:command "g" "Visit worktree" visit))
(transient:add! git-mode:dispatch-menu #f (transient:command "Z" "Worktree" show-menu))
(keys:bind! git-mode:keymap "Z" show-menu)
(keys:bind! git-mode:keymap "%" show-menu)
(keys:remap! worktree-section-keys git-mode:delete-thing delete)
(keys:remap! worktree-section-keys git-mode:visit-thing visit)

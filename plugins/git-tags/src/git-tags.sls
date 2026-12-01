#!tuna
(import (git-mode) (git) (with-editor) (transient) (ask) (keys) (commands) (options))

(options:define-option arguments '() (lambda (v) (and (list? v) (for-all string? v))) "The arguments the tag menu starts with.")

(transient:define-menu menu "Making, deleting and pruning tags." (title "Tag") (arguments arguments))

(define (%tag-names repository) (map git:tag-name (git:tags repository)))

(define (%at-point types) (git-mode:value-at-point types))

(define (%read-create)
  (let* ([repository (git-mode:current-repository)]
         [name (ask:line-with-candidates "Create tag: " (%tag-names repository) #f)]
         [default (or (%at-point '(branch commit)) (git:status-branch (git:status repository)))]
         [revision (ask:line-with-candidates (git-mode:question "Place tag on" default) (git:refs repository) default)])
    (list name (if (and (string=? revision "") default) default revision))))

(commands:define-command (create [name+revision (%read-create)] [annotate (commands:prefix-argument)] [arguments (transient:arguments menu)])
  "Makes tag NAME at REVISION; with C-u, annotated, its message written in TAG_EDITMSG."
  (let ([arguments (if (and annotate (not (member "--annotate" arguments))) (cons "--annotate" arguments) arguments)])
    (git-mode:start (git-mode:current-repository) (append '("tag") arguments name+revision) (lambda (command) (void))
                    (with-editor:environment "GIT_EDITOR"))
    (void)))

;; As Magit, several tags are always asked about, whatever
;; git-mode:no-confirm holds.
(define (%read-delete)
  (let ([selected (git-mode:region-values 'tag)])
    (if (fx> (length selected) 1)
        (if (ask:y-or-n? (git-mode:question-with-items selected (format "Delete ~a tags? " (length selected)))) selected (error 'git-tags:delete "Abort"))
        (let* ([repository (git-mode:current-repository)] [names (%tag-names repository)] [default (%at-point '(tag))])
          (when (null? names)
            (error 'git-tags:delete "No tag found"))
          (list (ask:choice (git-mode:question "Delete tag" default)
                            (map (lambda (n) (cons n n)) (if (and default (member default names)) (cons default (remove default names)) names))))))))

(commands:define-command (delete [tags (%read-delete)])
  "Deletes TAGS."
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository (lambda () (git:run repository (append '("tag" "-d") tags))))))

(define (%agreed? names singular plural)
  (and (pair? names)
       (ask:y-or-n? (if (null? (cdr names))
                        (string-append singular)
                        (git-mode:question-with-items names plural)))))

(commands:define-command (prune [remote (git-mode:read-remote "Prune tags using remote")])
  "Offers to delete the tags that exist locally and not on REMOTE, and those on REMOTE and not locally."
  (let* ([repository (git-mode:current-repository)] [tags (%tag-names repository)]
         [remote-tags (fold-right (lambda (pair acc)
                                    (let ([ref (car pair)])
                                      (if (and (> (string-length ref) 10) (string=? "refs/tags/" (substring ref 0 10))
                                               (not (string=? "^{}" (substring ref (max 0 (- (string-length ref) 3)) (string-length ref)))))
                                          (cons (substring ref 10 (string-length ref)) acc)
                                          acc)))
                                  '() (git-mode:ls-remote repository remote '("refs/tags/*")))]
         [local-only (filter (lambda (t) (not (member t remote-tags))) tags)]
         [remote-only (filter (lambda (t) (not (member t tags))) remote-tags)])
    (if (and (null? local-only) (null? remote-only))
        (ask:message "Same tags exist locally and remotely")
        (let ([delete-local (if (%agreed? local-only (string-append "Delete " (if (pair? local-only) (car local-only) "") " locally? ")
                                          (format "Delete ~a tags locally? " (length local-only)))
                                local-only '())]
              [delete-remote (if (%agreed? remote-only (string-append "Delete " (if (pair? remote-only) (car remote-only) "") " from remote? ")
                                           (format "Delete ~a tags from remote? " (length remote-only)))
                                 remote-only '())])
          (git-mode:call-with-failures-reported repository
            (lambda ()
              (unless (null? delete-local)
                (git:run repository (append '("tag" "-d") delete-local)))
              (unless (null? delete-remote)
                (git-mode:start repository (append (list "push" remote) (map (lambda (t) (string-append ":" t)) delete-remote))
                                (lambda (command) (void))))))))))

(commands:define-command (show-menu)
  "Shows the tag menu."
  (git-mode:current-repository)
  (transient:show! menu))

(transient:add! menu "Arguments"
  (transient:switch "- f" "Force" "--force")
  (transient:switch "- e" "Edit message" "--edit")
  (transient:switch "- a" "Annotate" "--annotate")
  (transient:switch "- s" "Sign" "--sign")
  (transient:valued-switch "- u" "Sign as" "--local-user=" (lambda (q) (ask:line q))))
(transient:add! menu "Create" (transient:command "t" "tag" create))
(transient:add! menu "Do"
  (transient:command "k" "delete" delete)
  (transient:command "p" "prune" prune))
(transient:add! git-mode:dispatch-menu #f (transient:command "t" "Tag" show-menu))
(keys:bind! git-mode:keymap "t" show-menu)
(keys:remap! git-mode:tag-section-keys git-mode:delete-thing delete)

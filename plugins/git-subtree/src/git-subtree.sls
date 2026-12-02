#!tuna
(import (git) (git-mode) (transient) (ask) (keys) (commands))

(transient:define-menu menu "Importing another repository's history under a folder, and exporting a folder's history." (title "Subtree"))

(transient:define-menu import-menu "Adding, merging and pulling subtrees.")

(transient:define-menu export-menu "Pushing and splitting a subtree's history.")

(define (%starts? s prefix) (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (%without-slash path)
  (if (and (fx> (string-length path) 1) (char=? (string-ref path (fx- (string-length path) 1)) #\/))
      (substring path 0 (fx- (string-length path) 1))
      path))

;; As Magit's magit-subtree-read-prefix.
(define (%read-prefix question)
  (let* ([root (git:repository-root (git-mode:current-repository))] [answer (ask:file-name question root)])
    (cond
      [(not (and (fx> (string-length answer) 0) (char=? (string-ref answer 0) #\/))) answer]
      [(%starts? answer root) (%without-slash (substring answer (string-length root) (string-length answer)))]
      [else (error 'git-subtree (string-append answer " isn't inside the repository at " root))])))

(define (%prefix menu question)
  (or (transient:argument-value (transient:arguments menu) "--prefix=") (%read-prefix (string-append question ": "))))

(define (%arguments menu) (remp (lambda (a) (%starts? a "--prefix=")) (transient:arguments menu)))

;; As Magit's magit-read-remote-or-url.
(define (%read-remote-or-url question)
  (let* ([repository (git-mode:current-repository)] [default (git-mode:default-remote repository)]
         [answer (ask:line-with-candidates (git-mode:question question default) (append (git:remotes repository) '("https://" "git://" "git@")) default)])
    (cond
      [(not (string=? answer "")) answer]
      [default default]
      [else (error 'git-subtree "Nothing selected")])))

(define (%read-ref question remote)
  (let ([repository (git-mode:current-repository)])
    (ask:message "Determining available refs...")
    (let ([refs (fold-right (lambda (pair acc)
                              (let ([ref (car pair)])
                                (if (and (fx>= (string-length ref) 3) (string=? "^{}" (substring ref (fx- (string-length ref) 3) (string-length ref))))
                                    acc
                                    (cons ref acc))))
                            '() (git-mode:ls-remote repository remote '()))])
      (ask:message "Determining available refs...done")
      (let ([answer (ask:line-with-candidates (string-append question ": ") refs #f)])
        (when (string=? answer "")
          (error 'git-subtree "Nothing selected"))
        answer))))

(define (%subtree! subcommand prefix arguments)
  (git-mode:start (git-mode:current-repository) (append (list "subtree" subcommand (string-append "--prefix=" prefix)) arguments)
                  (lambda (command) (void)))
  (void))

(define (%read-from question menu)
  (let* ([prefix (%prefix menu question)] [remote (%read-remote-or-url "From repository")] [ref (%read-ref "Ref" remote)])
    (values prefix remote ref (%arguments menu))))

(define (%read-commit question menu)
  (let* ([prefix (%prefix menu question)] [commit (git-mode:read-word "Commit")])
    (values prefix commit (%arguments menu))))

(commands:define-command (add [(prefix repository ref arguments) (%read-from "Add subtree" import-menu)])
  "Adds REF of REPOSITORY as a new subtree at PREFIX."
  (%subtree! "add" prefix (append arguments (list repository ref))))

(commands:define-command (add-commit [(prefix commit arguments) (%read-commit "Add subtree" import-menu)])
  "Adds COMMIT as a new subtree at PREFIX."
  (%subtree! "add" prefix (append arguments (list commit))))

(commands:define-command (merge [(prefix commit arguments) (%read-commit "Merge into subtree" import-menu)])
  "Merges COMMIT into the subtree at PREFIX."
  (%subtree! "merge" prefix (append arguments (list commit))))

(commands:define-command (pull [(prefix repository ref arguments) (%read-from "Pull into subtree" import-menu)])
  "Pulls REF of REPOSITORY into the subtree at PREFIX."
  (%subtree! "pull" prefix (append arguments (list repository ref))))

(define (%read-push)
  (let* ([prefix (%prefix export-menu "Push subtree")] [remote (%read-remote-or-url "To repository")] [ref (git-mode:read-word "To reference")])
    (values prefix remote ref (%arguments export-menu))))

(commands:define-command (push [(prefix repository ref arguments) (%read-push)])
  "Extracts the history of the subtree at PREFIX and pushes it to REF of REPOSITORY."
  (%subtree! "push" prefix (append arguments (list repository ref))))

(commands:define-command (split [(prefix commit arguments) (%read-commit "Split subtree" export-menu)])
  "Extracts the history of the subtree at PREFIX, up to COMMIT."
  (%subtree! "split" prefix (append arguments (list commit))))

(commands:define-command (show-menu)
  "Shows the subtree menu."
  (git-mode:current-repository)
  (transient:show! menu))

(commands:define-command (show-import-menu)
  "Shows the menu of subtree imports."
  (transient:show! import-menu))

(commands:define-command (show-export-menu)
  "Shows the menu of subtree exports."
  (transient:show! export-menu))

(define (%prefix-switch) (transient:valued-switch "- P" "Prefix" "--prefix=" %read-prefix))

(transient:add! menu "Subtree actions"
  (transient:command "i" "Import" show-import-menu)
  (transient:command "e" "Export" show-export-menu))
(transient:add! import-menu "Arguments"
  (%prefix-switch)
  (transient:valued-switch "- m" "Message" "--message=" (lambda (q) (ask:line q)))
  (transient:switch "- s" "Squash" "--squash"))
(transient:add! import-menu "Subtree import actions"
  (transient:command "a" "Add" add)
  (transient:command "c" "Add commit" add-commit)
  (transient:command "m" "Merge" merge)
  (transient:command "f" "Pull" pull))
(transient:add! export-menu "Arguments"
  (%prefix-switch)
  (transient:valued-switch "- a" "Annotate" "--annotate=" (lambda (q) (ask:line q)))
  (transient:valued-switch "- b" "Branch" "--branch=" (lambda (q) (ask:line q)))
  (transient:valued-switch "- o" "Onto" "--onto=" (lambda (q) (git-mode:read-branch-or-commit "Onto")))
  (transient:switch "- i" "Ignore joins" "--ignore-joins")
  (transient:switch "- j" "Rejoin" "--rejoin"))
(transient:add! export-menu "Subtree export actions"
  (transient:command "p" "Push" push)
  (transient:command "s" "Split" split))
(transient:add! git-mode:dispatch-menu #f (transient:command "O" "Subtree" show-menu))
(keys:bind! git-mode:keymap "O" show-menu)

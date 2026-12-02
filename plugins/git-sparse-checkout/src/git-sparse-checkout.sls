#!tuna
(import (git) (git-mode) (git-status) (transient) (ask) (keys) (commands) (hooks))

(define (%bool-config repository key)
  (guard (c [(git:failed-condition? c) #f])
    (equal? '("true") (git:output-lines (git:query repository (list "config" "--type=bool" "--get" key))))))

;; git keeps core.sparseCheckout in a worktree's own configuration file,
;; which git config reads, so the state is read with git, in a task.
(define (%sparse? repository) (%bool-config repository "core.sparseCheckout"))

(define (%cone? repository) (%bool-config repository "core.sparseCheckoutCone"))

(transient:define-menu menu "Choosing which folders a sparse working tree holds, in git's cone mode." (title "Sparse checkout"))

;; The menu draws at once and reads the state after, in its scope, so a
;; key typed meanwhile finds every entry it could mean.
(define-record-type %menu-scope
  (sealed #t)
  (fields (mutable sparse)))

(define (%scope-sparse) (let ([s (transient:scope)]) (if (%menu-scope? s) (%menu-scope-sparse s) 'unknown)))

(define (%shown-sparse?) (not (eq? (%scope-sparse) #f)))

(define (%shown-whole?) (not (eq? (%scope-sparse) #t)))

(define (%start! arguments)
  (git-mode:start (git-mode:current-repository) arguments (lambda (command) (void)))
  (void))

(commands:define-command (enable [arguments (transient:arguments menu)])
  "Makes the working tree a sparse checkout in cone mode, with git sparse-checkout set --cone."
  (%start! (append '("sparse-checkout" "set" "--cone") arguments)))

(commands:define-command (disable)
  "Makes the working tree whole again, keeping the rules for a later enable."
  (%start! '("sparse-checkout" "disable")))

(commands:define-command (reapply)
  "Applies the rules to the working tree again, as after a merge or rebase checked other files out."
  (%start! '("sparse-checkout" "reapply")))

(define (%folders repository)
  (map (lambda (f) (string-append f "/"))
       (filter (lambda (f) (not (string=? f "")))
               (map utf8->string (%split-nul (git:query repository '("ls-tree" "-z" "--full-tree" "-r" "-d" "--name-only" "HEAD")))))))

(define (%split-nul bytes)
  (let ([n (bytevector-length bytes)])
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(fx= i n) (reverse (if (fx< start i) (cons (let ([b (make-bytevector (fx- i start))]) (bytevector-copy! bytes start b 0 (fx- i start)) b) acc) acc))]
        [(fx= (bytevector-u8-ref bytes i) 0)
         (loop (fx+ i 1) (fx+ i 1) (cons (let ([b (make-bytevector (fx- i start))]) (bytevector-copy! bytes start b 0 (fx- i start)) b) acc))]
        [else (loop (fx+ i 1) start acc)]))))

(define (%included repository)
  (if (%cone? repository)
      (map (lambda (f) (string-append f "/")) (git:output-lines (git:query repository '("sparse-checkout" "list"))))
      '()))

(define (%split-commas s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) #\,) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%read-folders question candidates)
  (filter (lambda (s) (not (string=? s ""))) (%split-commas (ask:line-with-candidates question candidates #f))))

(define (%starts? s prefix) (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

;; As Magit's magit-sparse-checkout--auto-enable, but waiting for the
;; enable, so one git refuses stops the folders being set.
(define (%enable-for-folders! repository)
  (if (%sparse? repository)
      (unless (%cone? repository)
        (error 'git-sparse-checkout "Sparse checkout needs cone mode"))
      (git-mode:run repository '("sparse-checkout" "set" "--cone"))))

(define (%with-folders! repository subcommand folders)
  (git-mode:call-with-failures-reported repository
    (lambda ()
      (%enable-for-folders! repository)
      (%start! (append (list "sparse-checkout" subcommand) folders)))))

(commands:define-command (set [folders (%read-folders "Include these directories: " (%folders (git-mode:current-repository)))])
  "Makes the working tree hold FOLDERS, with git sparse-checkout set, making it sparse first when it is not."
  (%with-folders! (git-mode:current-repository) "set" folders))

(define (%read-add)
  (let* ([repository (git-mode:current-repository)] [included (%included repository)])
    (%read-folders "Add these directories: "
                   (remp (lambda (f) (exists (lambda (i) (%starts? f i)) included)) (%folders repository)))))

(commands:define-command (add [folders (%read-add)])
  "Adds FOLDERS to the working tree, with git sparse-checkout add, making it sparse first when it is not."
  (%with-folders! (git-mode:current-repository) "add" folders))

(commands:define-command (show-menu)
  "Shows the sparse checkout menu."
  (let ([repository (git-mode:current-repository)] [scope (make-%menu-scope 'unknown)])
    (transient:show! menu scope)
    (%menu-scope-sparse-set! scope (%sparse? repository))))

(define (header repository status)
  (if (%sparse? repository)
      (let ([folders (%included repository)])
        (list (list (git-mode:face-span "git-status.header" "Sparse!   ")
                    (case (length folders)
                      [(0) "top-level directory"]
                      [(1) (car folders)]
                      [else (format "~a directories" (length folders))]))))
      '()))

(transient:add! menu "Arguments for enabling"
  (transient:shown-if %shown-whole? (transient:switch "- i" "Use sparse index" "--sparse-index")))
(transient:add! menu "Actions"
  (transient:shown-if %shown-whole? (transient:command "e" "Enable sparse checkout" enable))
  (transient:shown-if %shown-sparse? (transient:command "d" "Disable sparse checkout" disable))
  (transient:shown-if %shown-sparse? (transient:command "r" "Reapply rules" reapply))
  (transient:command "s" "Set directories" set)
  (transient:command "a" "Add directories" add))
(keys:bind! git-mode:keymap ">" show-menu)

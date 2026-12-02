#!tuna
(import (git) (git-mode) (git-status) (files) (transient) (ask) (keys) (commands) (hooks) (options) (tables))

(define-enumeration push-default (ask yes no) %push-defaults)

(options:define-option set-push-default (push-default ask)
  (lambda (v) (and (memq v (enum-set->list (enum-set-universe (%push-defaults)))) #t))
  "Whether a clone with a working tree sets remote.pushDefault to its remote: ask, yes or no, values of git-clone:push-default.")

(options:define-option set-remote-head? #f boolean? "Whether a clone keeps its remote's HEAD, refs/remotes/REMOTE/HEAD.")

(options:define-option always-menu? #f boolean? "Whether C shows the clone menu without C-u.")

(options:define-option folder #f (lambda (v) (or (not v) (procedure? v)))
  "A procedure of the URL returning the folder Clone to: starts in, or #f for the current folder.")

(hooks:define-hook cloned "Called with the new repository after a clone succeeds, before its status shows.")

(define-record-type (%host host host?)
  (sealed #t)
  (fields name user)
  (protocol
    (lambda (new)
      (lambda (name user)
        (unless (string? name) (assertion-violation 'git-clone:host "not a string" name))
        (unless (string? user) (assertion-violation 'git-clone:host "not a string" user))
        (new name user)))))

(define (host-name h) (unless (host? h) (assertion-violation 'git-clone:host-name "not a git-clone:host" h)) (%host-name h))

(define (host-user h) (unless (host? h) (assertion-violation 'git-clone:host-user "not a git-clone:host" h)) (%host-user h))

(tables:define-table names
  "Prefixes to git-clone:host records: a source starting with a prefix, and holding no colon after it, names a repository on that host; the longest prefix that fits is used, the empty one when no other does.")

(tables:define-table url-format
  "Hosts to the formats that make a URL from a host and an OWNER/NAME, each with ~a for the host, then ~a for the name; #t is every other host.")

(transient:define-menu menu "Cloning a repository: how much of it, how it is set up, and what it shares." (title "Clone"))

(define (%starts? s prefix) (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (%contains? s part)
  (let loop ([i 0])
    (and (fx<= (fx+ i (string-length part)) (string-length s))
         (or (string=? part (substring s i (fx+ i (string-length part)))) (loop (fx+ i 1))))))

(define (%config key)
  (let ([r (git-mode:find-current-repository)])
    (if r (git:config r key) (git:global-config key))))

(define (%name->url source)
  (let ([entry (fold-left (lambda (best e)
                            (let ([prefix (car e)])
                              (if (and (string? prefix) (%starts? source prefix)
                                       (not (%contains? (substring source (string-length prefix) (string-length source)) ":"))
                                       (or (not best) (fx> (string-length prefix) (string-length (car best)))))
                                  e
                                  best)))
                          #f (tables:entries names))])
    (unless entry
      (error 'git-clone "Not an url and no matching entry in git-clone:names"))
    (let* ([h (cdr entry)] [repo (substring source (string-length (car entry)) (string-length source))]
           [name (cond
                   [(%contains? repo "/") repo]
                   [(%contains? (host-user h) ".")
                    (let ([user (%config (host-user h))])
                      (unless user
                        (error 'git-clone (string-append "Set " (host-user h) " or specify owner explicitly")))
                      (string-append user "/" repo))]
                   [else (string-append (host-user h) "/" repo)])])
      (format (tables:ref url-format (host-name h) (tables:ref url-format #t "git@~a:~a.git")) (host-name h) name))))

(define (%read-source)
  (case (ask:multiple-choice "Clone from "
          (list (ask:option "u" "url or name" 'url) (ask:option "p" "path" 'path) (ask:option "l" "local url" 'local)
                (ask:option "b" "bundle" 'bundle)))
    [(url) (let ([s (git-mode:read-word "Clone from url or name")]) (if (or (%contains? s "://") (%contains? s "@")) s (%name->url s)))]
    [(path) (files:expanded-path (ask:file-name "Clone repository: "))]
    [(local) (string-append "file://" (files:expanded-path (ask:file-name "Clone repository: file://")))]
    [else (files:expanded-path (ask:file-name "Clone from bundle: "))]))

(define (%url-name url)
  (let* ([end (cond
                [(and (fx>= (string-length url) 5) (string=? "/.git" (substring url (fx- (string-length url) 5) (string-length url)))) (fx- (string-length url) 5)]
                [(and (fx>= (string-length url) 4) (string=? ".git" (substring url (fx- (string-length url) 4) (string-length url)))) (fx- (string-length url) 4)]
                [else (string-length url)])]
         [start (let find ([i end]) (if (and (fx> i 0) (not (memv (string-ref url (fx- i 1)) '(#\/ #\:)))) (find (fx- i 1)) i))])
    (and (fx< start end) (substring url start end))))

(define (%with-slash path)
  (if (and (fx> (string-length path) 0) (char=? (string-ref path (fx- (string-length path) 1)) #\/)) path (string-append path "/")))

(define (%read-arguments)
  (let* ([url (%read-source)]
         [start (or (and (folder) ((folder) url)) (files:directory) (getenv "HOME"))]
         [to (files:expanded-path (ask:file-name "Clone to: " (%with-slash start) (%url-name url)))])
    (values url to (transient:arguments menu))))

(define (%folder-empty? f) (null? (directory-list f)))

(define (%sparse-steps remote repository)
  (list '("sparse-checkout" "set" "--cone") (list "checkout" (git:head-branch repository))))

(define (%no-steps remote repository) '())

;; Unlike Magit's, a step git refuses stops the steps after it, so no
;; later step sets up a clone half done.
(define (%clone! url to arguments more-steps)
  (let* ([checkout? (not (and (pair? arguments) (member (car arguments) '("--bare" "--mirror"))))]
         [remote (or (transient:argument-value arguments "--origin=") (%config "clone.defaultRemote") "origin")]
         [push-default? (and checkout?
                             (case (set-push-default)
                               [(yes) #t]
                               [(ask) (ask:y-or-n? (string-append "Set `remote.pushDefault' to \"" remote "\"? "))]
                               [else #f]))]
         [to (let* ([to (%with-slash to)] [path (substring to 0 (fx- (string-length to) 1))])
               (cond
                 [(not (file-exists? path)) to]
                 [(not (file-directory? path)) (error 'git-clone (string-append to " already exists and is not a directory"))]
                 [(%folder-empty? to) to]
                 [else
                  (let ([inside (and (%url-name url) (%with-slash (string-append to (%url-name url))))])
                    (when (or (not inside) (file-exists? inside))
                      (error 'git-clone (string-append (or inside to) " already exists")))
                    inside)]))]
         [path (substring to 0 (fx- (string-length to) 1))]
         [steps (lambda (repository)
                  (append (if (and checkout? push-default?) (list (list "config" "remote.pushDefault" remote)) '())
                          (if (and checkout? (not (set-remote-head?))) (list (list "remote" "set-head" remote "--delete")) '())
                          (if checkout? (more-steps remote repository) '())))])
    (ask:message (string-append "Cloning into " path "..."))
    (git-mode:clone url path arguments
      (lambda (command)
        (when (eqv? (git:command-exit command) 0)
          (let ([repository (git:find-repository path)])
            (when repository
              (git-mode:continue repository (lambda () (%after-clone! repository steps))))))))
    (void)))

(define (%after-clone! repository steps)
  (let run ([remaining (steps repository)])
    (when (pair? remaining)
      (git-mode:run repository (car remaining))
      (run (cdr remaining))))
  (cloned repository)
  (git-status:show repository))

(commands:define-command (regular [(url to arguments) (%read-arguments)])
  "Clones the repository at URL into TO and shows its status."
  (%clone! url to arguments %no-steps))

(define (%read-shallow)
  (let-values ([(url to arguments) (%read-arguments)])
    (values url to arguments (if (commands:prefix-argument) (ask:number "Depth: ") 1))))

(commands:define-command (shallow [(url to arguments depth) (%read-shallow)])
  "Clones the last DEPTH commits of the repository at URL into TO, one with no C-u, and shows its status."
  (%clone! url to (cons (format "--depth=~a" depth) arguments) %no-steps))

(define (%read-with question)
  (let-values ([(url to arguments) (%read-arguments)])
    (values url to arguments (ask:line question))))

(commands:define-command (shallow-since [(url to arguments date) (%read-with "Exclude commits before: ")])
  "Clones the repository at URL into TO without the commits before DATE."
  (%clone! url to (cons (string-append "--shallow-since=" date) arguments) %no-steps))

(commands:define-command (shallow-exclude [(url to arguments exclude) (%read-with "Exclude commits reachable from: ")])
  "Clones the repository at URL into TO without the commits reachable from the branch or tag EXCLUDE."
  (%clone! url to (cons (string-append "--shallow-exclude=" exclude) arguments) %no-steps))

(commands:define-command (sparse [(url to arguments) (%read-arguments)])
  "Clones the repository at URL into TO as a sparse checkout of its top folder."
  (%clone! url to (cons "--no-checkout" arguments) %sparse-steps))

(commands:define-command (bare [(url to arguments) (%read-arguments)])
  "Clones the repository at URL into TO as a bare repository."
  (%clone! url to (cons "--bare" arguments) %no-steps))

(commands:define-command (mirror [(url to arguments) (%read-arguments)])
  "Clones the repository at URL into TO as a mirror."
  (%clone! url to (cons "--mirror" arguments) %no-steps))

(commands:define-command (clone [menu? (or (and (commands:prefix-argument) #t) (always-menu?))])
  "Clones a repository and shows its status, as git-clone:regular; with C-u, or while git-clone:always-menu? holds, shows the clone menu."
  (if menu?
      (transient:show! menu)
      (commands:run regular)))

(define (%read-folder q) (files:expanded-path (ask:file-name q)))

(tables:set! names "" (host "github.com" "github.user"))
(tables:set! names "github:" (host "github.com" "github.user"))
(tables:set! names "gh:" (host "github.com" "github.user"))
(tables:set! names "gitlab:" (host "gitlab.com" "gitlab.user"))
(tables:set! names "gl:" (host "gitlab.com" "gitlab.user"))
(tables:set! names "sourcehut:" (host "git.sr.ht" "sourcehut.user"))
(tables:set! names "sh:" (host "git.sr.ht" "sourcehut.user"))
(tables:set! url-format "git.sr.ht" "git@~a:~a")
(tables:set! url-format #t "git@~a:~a.git")
(transient:add! menu "Fetch arguments"
  (transient:switch "- B" "Clone a single branch" "--single-branch")
  (transient:switch "- n" "Do not clone tags" "--no-tags")
  (transient:at-level 6 (transient:switch "- S" "Clones submodules" "--recurse-submodules"))
  (transient:at-level 7 (transient:switch "- l" "Do not optimize" "--no-local")))
(transient:add! menu "Setup arguments"
  (transient:valued-switch "- o" "Set name of remote" "--origin=" (lambda (q) (ask:line q)))
  (transient:valued-switch "- b" "Set HEAD branch" "--branch=" (lambda (q) (ask:line q)))
  (transient:at-level 7 (transient:valued-switch "- f" "Filter some objects" "--filter=" (lambda (q) (ask:line-with-candidates q '("blob:none" "tree:0")))))
  (transient:at-level 7 (transient:valued-switch "- g" "Separate git directory" "--separate-git-dir=" %read-folder))
  (transient:at-level 6 (transient:valued-switch "- t" "Use template directory" "--template=" %read-folder)))
(transient:add! menu "Local sharing arguments"
  (transient:at-level 7 (transient:switch "- s" "Share objects" "--shared"))
  (transient:switch "- h" "Do not use hardlinks" "--no-hardlinks"))
(transient:add! menu "Clone"
  (transient:command "C" "regular" regular)
  (transient:command "s" "shallow" shallow)
  (transient:at-level 7 (transient:command "d" "shallow since date" shallow-since))
  (transient:at-level 7 (transient:command "e" "shallow excluding" shallow-exclude))
  (transient:at-level 6 (transient:command ">" "sparse checkout" sparse))
  (transient:command "b" "bare" bare)
  (transient:command "m" "mirror" mirror))
(transient:add! git-mode:dispatch-menu #f (transient:command "C" "Clone" clone))
(keys:bind! git-mode:keymap "C" clone)

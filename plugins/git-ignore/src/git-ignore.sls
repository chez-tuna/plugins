#!tuna
(import (git) (git-mode) (files) (buffers) (transient) (ask) (keys) (commands))

(transient:define-menu menu "Writing ignore rules, and the index's skip-worktree and assume-unchanged flags." (title "Gitignore"))

(define (%starts? s prefix) (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (%root) (git:repository-root (git-mode:current-repository)))

(define (%current-file)
  (let* ([root (%root)] [b (buffers:current)] [path (and b (files:path b))])
    (if (and path (%starts? path root))
        (substring path (string-length root) (string-length path))
        (git-mode:value-at-point '(file)))))

(define (%status-paths repository listing folder)
  (let ([out (git:query repository (append (list "status" "-z" "--porcelain" listing) (if folder (list "--" folder) '())))])
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(fx= i (bytevector-length out)) (reverse acc)]
        [(fx= (bytevector-u8-ref out i) 0)
         (let ([entry (utf8->string (let ([b (make-bytevector (fx- i start))]) (bytevector-copy! out start b 0 (fx- i start)) b))])
           (loop (fx+ i 1) (fx+ i 1) (if (and (fx> (string-length entry) 3) (%starts? entry "??")) (cons (substring entry 3 (string-length entry)) acc) acc)))]
        [else (loop (fx+ i 1) start acc)]))))

(define (%last-slash s) (let find ([i (fx- (string-length s) 1)]) (cond [(fx< i 0) #f] [(char=? (string-ref s i) #\/) i] [else (find (fx- i 1))])))

;; As Emacs's file-name-extension: a leading dot starts no extension.
(define (%extension file)
  (let* ([slash (%last-slash file)] [name (if slash (substring file (fx+ slash 1) (string-length file)) file)]
         [dot (let find ([i (fx- (string-length name) 1)]) (cond [(fx<= i 0) #f] [(char=? (string-ref name i) #\.) i] [else (find (fx- i 1))]))])
    (and dot (substring name (fx+ dot 1) (string-length name)))))

(define (%adjoin x l) (if (member x l) l (append l (list x))))

;; As Magit's magit--gitignore-patterns.
(define (%patterns repository folder)
  (let* ([relative (and folder (substring folder (string-length (git:repository-root repository)) (string-length folder)))]
         [strip (lambda (p) (if relative (substring p (string-length relative) (string-length p)) p))]
         [files (map strip (%status-paths repository "--untracked-files=all" folder))]
         [folders (map strip (filter (lambda (p) (char=? (string-ref p (fx- (string-length p) 1)) #\/))
                                     (%status-paths repository "--untracked-files=normal" folder)))])
    (let loop ([fs files] [globs '()] [folder-globs '()])
      (if (null? fs)
          (list-sort string<? (append globs (map (lambda (p) (string-append "/" p)) (append files folders folder-globs))))
          (let ([ext (%extension (car fs))] [slash (%last-slash (car fs))])
            (loop (cdr fs)
                  (if ext (%adjoin (string-append "*." ext) globs) globs)
                  (if (and ext slash) (%adjoin (string-append (substring (car fs) 0 (fx+ slash 1)) "*." ext) folder-globs) folder-globs)))))))

(define (%read-rule folder)
  (let* ([repository (git-mode:current-repository)] [choices (%patterns repository folder)]
         [file (%current-file)]
         [file (and file folder (%starts? (string-append (git:repository-root repository) file) folder)
                    (substring file (fx- (string-length folder) (string-length (git:repository-root repository))) (string-length file)))]
         [file (or file (and (not folder) (%current-file)))]
         [default (and file
                       (let ([rule (string-append "/" file)])
                         (cond
                           [(member rule choices) rule]
                           [(let ([ext (%extension rule)]) (and ext (member (string-append "*." ext) choices) (string-append "*." ext)))]
                           [else #f])))]
         [answer (ask:line-with-candidates (git-mode:question "File or pattern to ignore" default) choices default)])
    (cond
      [(not (string=? answer "")) answer]
      [default default]
      [else (error 'git-ignore "Nothing selected")])))

(define (%doubled-backslashes rule)
  (list->string (fold-right (lambda (c acc) (if (char=? c #\\) (cons* c c acc) (cons c acc))) '() (string->list rule))))

(define (%parent path) (let ([slash (%last-slash path)]) (and slash (substring path 0 slash))))

;; As Magit's magit--gitignore.
(define (%append-rule! rule file)
  (let ([folder (%parent file)])
    (when (and folder (not (file-exists? folder)))
      (files:make-folder folder)))
  (let* ([old (if (file-exists? file) (call-with-port (open-file-input-port file) (lambda (p) (let ([b (get-bytevector-all p)]) (if (eof-object? b) #vu8() b)))) #vu8())]
         [n (bytevector-length old)])
    (call-with-port (open-file-output-port file (file-options no-fail no-truncate append))
      (lambda (p)
        (when (and (fx> n 0) (not (fx= (bytevector-u8-ref old (fx- n 1)) 10)))
          (put-bytevector p #vu8(10)))
        (put-bytevector p (string->utf8 (string-append (%doubled-backslashes rule) "\n")))))))

(define (%ignore-and-stage! rule file)
  (let ([repository (git-mode:current-repository)])
    (%append-rule! rule file)
    (git-mode:call-with-failures-reported repository
      (lambda () (git-mode:run repository (list "add" "--" (substring file (string-length (git:repository-root repository)) (string-length file))))))))

(define (%ignore-privately! rule file)
  (%append-rule! rule file)
  (git-mode:refresh-repository (git-mode:current-repository)))

(commands:define-command (in-root [rule (%read-rule #f)])
  "Adds RULE to the root's .gitignore and stages the file."
  (%ignore-and-stage! rule (string-append (%root) ".gitignore")))

(define (%with-slash path)
  (if (and (fx> (string-length path) 0) (char=? (string-ref path (fx- (string-length path) 1)) #\/)) path (string-append path "/")))

(define (%read-in-folder)
  (let* ([root (%root)] [file (%current-file)]
         [start (if file (let ([slash (%last-slash file)]) (string-append root (if slash (substring file 0 (fx+ slash 1)) ""))) root)]
         [folder (%with-slash (files:expanded-path (ask:file-name "Limit rule to files in: " start) (substring root 0 (fx- (string-length root) 1))))])
    (values (%read-rule folder) folder)))

(commands:define-command (in-folder [(rule folder) (%read-in-folder)])
  "Adds RULE to FOLDER's .gitignore and stages the file."
  (%ignore-and-stage! rule (string-append (%with-slash folder) ".gitignore")))

(commands:define-command (privately [rule (%read-rule #f)])
  "Adds RULE to the repository's .git/info/exclude, which no other clone shares."
  (%ignore-privately! rule (string-append (git:repository-git-folder (git-mode:current-repository)) "info/exclude")))

(define (%excludes-file repository) (git:config repository "core.excludesFile"))

(define (%checked-excludes-file)
  (or (%excludes-file (git-mode:current-repository))
      (error 'git-ignore:everywhere "Variable core.excludesFile isn't set")))

(commands:define-command (everywhere [rule (begin (%checked-excludes-file) (%read-rule #f))])
  "Adds RULE to the file core.excludesFile names, which every repository of the user reads."
  (%ignore-privately! rule (files:expanded-path (%checked-excludes-file) (substring (%root) 0 (fx- (string-length (%root)) 1)))))

(define (%tracked repository arguments)
  (map utf8->string
       (let ([out (git:query repository (append '("ls-files" "-z") arguments))])
         (let loop ([i 0] [start 0] [acc '()])
           (cond
             [(fx= i (bytevector-length out)) (reverse acc)]
             [(fx= (bytevector-u8-ref out i) 0)
              (loop (fx+ i 1) (fx+ i 1) (cons (let ([b (make-bytevector (fx- i start))]) (bytevector-copy! out start b 0 (fx- i start)) b) acc))]
             [else (loop (fx+ i 1) start acc)])))))

(define (%flagged repository argument letters)
  (fold-right (lambda (entry acc)
                (if (and (fx> (string-length entry) 2) (memv (string-ref entry 0) letters))
                    (cons (substring entry 2 (string-length entry)) acc)
                    acc))
              '() (%tracked repository (list argument))))

(define (%skip-worktree-files repository) (%flagged repository "-t" '(#\S)))

(define (%assume-unchanged-files repository) (%flagged repository "-v" '(#\h #\s #\m #\r #\c #\k)))

;; As Magit's magit-read-file-choice: one file is taken without a question.
(define (%read-file-choice question files)
  (cond
    [(null? files) (error 'git-ignore "No file choices")]
    [(null? (cdr files)) (car files)]
    [else
     (let ([default (let ([f (%current-file)]) (and f (member f files) f))])
       (ask:choice (git-mode:question question default)
                   (map (lambda (f) (cons f f)) (if default (cons default (remp (lambda (f) (string=? f default)) files)) files))))]))

(define (%update-index! flag file)
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository
      (lambda () (git-mode:run repository (list "update-index" flag "--" file))))))

(commands:define-command (skip-worktree
                           [file (let ([r (git-mode:current-repository)])
                                   (%read-file-choice "Skip worktree for"
                                                      (let ([skipped (%skip-worktree-files r)]) (remp (lambda (f) (member f skipped)) (%tracked r '())))))])
  "Sets FILE's skip-worktree flag, with git update-index --skip-worktree."
  (%update-index! "--skip-worktree" file))

(commands:define-command (no-skip-worktree [file (%read-file-choice "Do not skip worktree for" (%skip-worktree-files (git-mode:current-repository)))])
  "Clears FILE's skip-worktree flag."
  (%update-index! "--no-skip-worktree" file))

(commands:define-command (assume-unchanged
                           [file (let ([r (git-mode:current-repository)])
                                   (%read-file-choice "Assume file to be unchanged"
                                                      (let ([assumed (%assume-unchanged-files r)]) (remp (lambda (f) (member f assumed)) (%tracked r '())))))])
  "Sets FILE's assume-unchanged flag, with git update-index --assume-unchanged."
  (%update-index! "--assume-unchanged" file))

(commands:define-command (no-assume-unchanged [file (%read-file-choice "Do not assume file to be unchanged" (%assume-unchanged-files (git-mode:current-repository)))])
  "Clears FILE's assume-unchanged flag."
  (%update-index! "--no-assume-unchanged" file))

;; The menu draws at once and reads core.excludesFile after, in its
;; scope, so a key typed meanwhile reaches the menu.
(define-record-type %menu-scope
  (sealed #t)
  (fields (mutable excludes)))

(commands:define-command (show-menu)
  "Shows the ignore menu."
  (let ([repository (git-mode:current-repository)] [scope (make-%menu-scope 'unknown)])
    (transient:show! menu scope)
    (%menu-scope-excludes-set! scope (%excludes-file repository))))

(define (%everywhere-description)
  (let ([excludes (let ([s (transient:scope)]) (if (%menu-scope? s) (%menu-scope-excludes s) 'unknown))])
    (string-append "privately for all repositories ("
                   (cond [(eq? excludes 'unknown) "…"] [excludes excludes] [else "core.excludesfile is not set"]) ")")))

(transient:add! menu "Gitignore"
  (transient:command "t" "shared at toplevel (.gitignore)" in-root)
  (transient:command "s" "shared in subdirectory (path/to/.gitignore)" in-folder)
  (transient:command "p" "privately (.git/info/exclude)" privately)
  (transient:command "g" %everywhere-description everywhere))
(transient:add! menu "Skip worktree"
  (transient:at-level 7 (transient:command "w" "do skip worktree" skip-worktree))
  (transient:at-level 7 (transient:command "W" "do not skip worktree" no-skip-worktree)))
(transient:add! menu "Assume unchanged"
  (transient:at-level 7 (transient:command "u" "do assume unchanged" assume-unchanged))
  (transient:at-level 7 (transient:command "U" "do not assume unchanged" no-assume-unchanged)))
(transient:add! git-mode:dispatch-menu #f (transient:command "i" "Ignore" show-menu))
(keys:bind! git-mode:keymap "i" show-menu)

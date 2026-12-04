#!tuna
(import (ask) (processes) (commands) (options) (tables)
        (only (plugins store) use-entry! try-use-entry entry-built? prune-entry!)
        (only (plugins installs) call-off-main install-id?)
        (only (plugins files) make-folders! string-prefix?))

(define %self (current-owner))

(define %main-thread (get-thread-id))

(define-enumeration missing (ask always never) %missings)

(define-enumeration reason (refused never no-platform no-tool wrong-hash failed) %reasons)

(options:define-option when-missing (missing ask) (lambda (v) (and (symbol? v) (enum-set-member? v (enum-set-universe (%missings)))))
  "What downloads:fetch! does with an artifact that is not on disk: ask whether to download it, always download it, or never.")

(define-condition-type &not-fetched &error %make-not-fetched not-fetched? (reason not-fetched-reason))

(tables:define-table artifacts "Maps an artifact's name to the artifact, made with downloads:artifact.")

(define-record-type (%artifact %make-artifact artifact?)
  (sealed #t)
  (fields title version program entries))

(define-record-type (%entry %make-entry entry?)
  (fields address sha256 size))

(define-record-type (%archive %make-archive %archive?)
  (parent %entry) (sealed #t)
  (fields unpacked-size path))

(define-record-type (%file %make-file %file?)
  (parent %entry) (sealed #t)
  (fields name))

(define (%folder-name? s) (and (string? s) (install-id? (string->symbol s))))

(define (%check-entry who address sha256 size)
  (unless (and (string? address) (or (string-prefix? "https://" address) (string-prefix? "file://" address)))
    (assertion-violation who "not an https or file address" address))
  (unless (and (string? sha256) (fx= (string-length sha256) 64)
               (for-all (lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f) (char<=? #\A c #\F))) (string->list sha256)))
    (assertion-violation who "not a SHA-256 in hexadecimal" sha256))
  (unless (and (integer? size) (exact? size) (> size 0))
    (assertion-violation who "not a size in bytes" size)))

(define (archive address sha256 size unpacked-size path)
  (%check-entry 'downloads:archive address sha256 size)
  (unless (and (integer? unpacked-size) (exact? unpacked-size) (> unpacked-size 0))
    (assertion-violation 'downloads:archive "not a size in bytes" unpacked-size))
  (unless (and (string? path) (fx> (string-length path) 0) (not (path-absolute? path)))
    (assertion-violation 'downloads:archive "not a relative path" path))
  (%make-archive address sha256 size unpacked-size path))

(define (file address sha256 size name)
  (%check-entry 'downloads:file address sha256 size)
  (unless (%folder-name? name)
    (assertion-violation 'downloads:file "not a file name" name))
  (%make-file address sha256 size name))

(define (%check-and-make-artifact title version program entries)
  (define who 'downloads:artifact)
  (unless (string? title)
    (assertion-violation who "not a string" title))
  (unless (%folder-name? version)
    (assertion-violation who "not a version: empty, holding a /, or starting with ." version))
  (unless (or (not program) (and (string? program) (fx> (string-length program) 0)))
    (assertion-violation who "not a program's name" program))
  (for-each (lambda (pair) (unless (entry? (cdr pair)) (assertion-violation who "not an entry" (cdr pair)))) entries)
  (%make-artifact title version program entries))

(define-syntax artifact
  (lambda (x)
    (define platforms '(linux-x86_64 linux-aarch64 macos-x86_64 macos-aarch64 any))
    (syntax-case x ()
      [(_ title version [name value] ...)
       (for-all identifier? #'(name ...))
       (let loop ([given #'(name ...)] [seen '()])
         (cond
           [(pair? given)
            (let ([n (syntax->datum (car given))])
              (unless (or (eq? n 'program) (memq n platforms))
                (syntax-violation 'downloads:artifact "unknown clause" x (car given)))
              (when (memq n seen)
                (syntax-violation 'downloads:artifact "clause given twice" x (car given)))
              (loop (cdr given) (cons n seen)))]
           [else
            (let ([clauses (map cons #'(name ...) #'(value ...))])
              (with-syntax ([program (let ([p (find (lambda (c) (eq? (syntax->datum (car c)) 'program)) clauses)])
                                       (if p (cdr p) #'#f))]
                            [((platform . entry) ...)
                             (filter (lambda (c) (not (eq? (syntax->datum (car c)) 'program))) clauses)])
                #'(%check-and-make-artifact title version program (list (cons 'platform entry) ...))))]))]
      [_ (syntax-violation 'downloads:artifact "expected (downloads:artifact title-expr version-expr clause ...)" x)])))

(define (%exported-name id)
  (let ([owner (current-owner)])
    (if (member owner '((init) (repl)))
        id
        (string->symbol (format "~{~a~^/~}:~a" owner id)))))

(define (%define-artifact! id a)
  (let ([name (%exported-name id)])
    (tables:set! artifacts name a)
    name))

(define-syntax define-artifact
  (lambda (x)
    (syntax-case x ()
      [(_ id title version clause ...)
       (identifier? #'id)
       #'(define-public id (%define-artifact! 'id (artifact title version clause ...)))]
      [_ (syntax-violation 'downloads:define-artifact "expected (downloads:define-artifact id title-expr version-expr clause ...)" x)])))

;; The name is a folder's, so one that is empty, holds a / or starts with
;; a . would name a folder outside the artifact's own.
(define (%artifact-of who name)
  (let ([a (and (install-id? name) (tables:ref artifacts name #f))])
    (unless (artifact? a)
      (assertion-violation who "not an artifact's name in downloads:artifacts" name))
    a))

(define (artifact-title name) (%artifact-title (%artifact-of 'downloads:artifact-title name)))

(define (artifact-version name) (%artifact-version (%artifact-of 'downloads:artifact-version name)))

(define (artifact-program name) (%artifact-program (%artifact-of 'downloads:artifact-program name)))

(define (platform)
  (case (machine-type)
    [(ta6le) 'linux-x86_64]
    [(tarm64le) 'linux-aarch64]
    [(ta6osx) 'macos-x86_64]
    [(tarm64osx) 'macos-aarch64]
    [else (machine-type)]))

(define (%entry-of a)
  (let ([found (or (assq (platform) (%artifact-entries a)) (assq 'any (%artifact-entries a)))])
    (and found (cdr found))))

(define (%check-main-thread who)
  (unless (fx= (get-thread-id) %main-thread)
    (assertion-violation who "not on the main thread")))

(define (%downloads-folder)
  (let ([cache (getenv "XDG_CACHE_HOME")])
    (string-append (if (and cache (fx> (string-length cache) 0)) cache (string-append (getenv "HOME") "/.cache"))
                   "/tuna/downloads")))

(define (%shown path)
  (let ([home (getenv "HOME")])
    (if (and home (fx> (string-length home) 0) (string-prefix? (string-append home "/") path))
        (string-append "~" (substring path (string-length home) (string-length path)))
        path)))

(define (%version-folder name a) (format "~a/~a/~a" (%downloads-folder) name (%artifact-version a)))

(define (%part folder) (string-append folder ".part"))

(define (%log-file name) (format "~a/~a.log" (%downloads-folder) name))

(define (%file-in folder entry)
  (string-append folder "/" (if (%archive? entry) (%archive-path entry) (%file-name entry))))

(define (%delete-part! folder) (delete-file (%part folder) #f))

;; A version is its folder, its mark and its partial download; its lock
;; files outlive it, as the store keeps them.
(define (%versions name)
  (let ([folder (format "~a/~a" (%downloads-folder) name)])
    (if (file-directory? folder)
        (fold-left
          (lambda (versions entry)
            (let ([version (cond
                             [(file-directory? (string-append folder "/" entry) #f) entry]
                             [(member (path-extension entry) '("built" "part")) (path-root entry)]
                             [else #f])])
              (if (and version (not (member version versions))) (cons version versions) versions)))
          '()
          (directory-list folder))
        '())))

(define (%other-folders name a)
  (map (lambda (version) (format "~a/~a/~a" (%downloads-folder) name version))
       (remp (lambda (version) (string=? version (%artifact-version a))) (%versions name))))

;; Each use lock is kept until Tuna exits, so no Tuna prunes a version a
;; program of this one runs from.
(define %held (make-hashtable string-hash string=?))

(define %fetches (make-hashtable string-hash string=?))

;; A fetch is marked once past its question: a caller that joins it while
;; the question waits is told nothing, since nothing downloads yet.
(define %downloading (make-hashtable string-hash string=?))

;; A title reads inside a sentence, as the speech model nemotron does, so
;; a message that starts with one is given its capital here.
(define (%sentence text)
  (if (fx= (string-length text) 0)
      text
      (string-append (string (char-upcase (string-ref text 0))) (substring text 1 (string-length text)))))

(define (path name)
  (%check-main-thread 'downloads:path)
  (let* ([a (%artifact-of 'downloads:path name)] [entry (%entry-of a)])
    (and entry
         (let ([folder (%version-folder name a)])
           (and (or (hashtable-contains? %held folder)
                    (let ([use (try-use-entry folder)])
                      (and use (begin (hashtable-set! %held folder use) #t))))
                (%file-in folder entry))))))

(define (%not-fetched kind text)
  (raise (condition (%make-not-fetched kind) (make-who-condition 'downloads:fetch!) (make-message-condition text))))

(define (%megabytes bytes) (exact (round (/ bytes 1000000))))

(define (%host address)
  (let* ([start (fx+ 3 (let loop ([i 0]) (if (string=? "://" (substring address i (fx+ i 3))) i (loop (fx+ i 1)))))]
         [end (let loop ([i start]) (if (or (fx= i (string-length address)) (char=? (string-ref address i) #\/)) i (loop (fx+ i 1))))])
    (if (fx= start end) address (substring address start end))))

(define (%sizes entry)
  (if (%archive? entry)
      (format "~a MB, ~a MB on disk" (%megabytes (%entry-size entry)) (%megabytes (%archive-unpacked-size entry)))
      (format "~a MB" (%megabytes (%entry-size entry)))))

(define (%question name a entry)
  (let ([update? (exists entry-built? (%other-folders name a))])
    (format "~a ~a ~a from ~a (~a) into ~a/? "
      (if update? "Update" "Download") (%artifact-title a)
      (if update? (string-append "to " (%artifact-version a)) (%artifact-version a))
      (%host (%entry-address entry)) (%sizes entry) (%shown (%downloads-folder)))))

(define (%last-line bytes)
  (let loop ([lines '()] [p (open-string-input-port (utf8->string bytes))])
    (let ([line (get-line p)])
      (if (eof-object? line)
          (or (find (lambda (line) (not (string=? line ""))) lines) "")
          (loop (cons line lines) p)))))

(define (%append-log! log text)
  (call-with-port (open-file-output-port log (file-options no-fail no-truncate append) (buffer-mode block) (native-transcoder))
    (lambda (p) (put-string p text))))

;; The fill's thread runs each program in a task on the main thread, where
;; processes runs its programs and a quit stops them; waiting in a task's
;; join, the thread is stopped at exit after them. The task hands its raise
;; over rather than raising, so it is reported once, by the fetch.
(define (%run log program arguments input)
  (let-values ([(how detail)
                (join-task
                  (spawn-task
                    (lambda (restore)
                      (guard (c [(not (cancelled? c)) (lambda () (raise c))])
                        (let-values ([(status output errors) (processes:run program arguments input)])
                          (lambda () (values status output errors)))))))])
    (unless (eq? how 'returned)
      (raise (make-cancelled how)))
    (let-values ([(status output errors) ((car detail))])
      (%append-log! log (format "$ ~a~{ ~a~}\n~astatus ~a\n" program arguments (utf8->string output) status))
      (values status output))))

;; A partial download stays for the next fetch to resume, unless its
;; hash is wrong: a resume keeps what it had, so every resume would keep
;; the wrong bytes. A complete partial is answered 416, which curl takes
;; as done.
(define (%fill! name a entry folder)
  (let ([part (%part folder)] [log (%log-file name)] [title (%artifact-title a)] [address (%entry-address entry)])
    (define (fail-with output)
      (%not-fetched (reason failed) (format "Downloading ~a failed: ~a" title (%last-line output))))
    (%append-log! log (format "Downloading ~a ~a from ~a\n" name (%artifact-version a) address))
    (let-values ([(status output)
                  (%run log "curl" (list "--fail" "--silent" "--show-error" "--location" "--continue-at" "-" "--output" part address) #f)])
      (unless (eqv? status 0) (fail-with output)))
    ;; macOS's sha256sum fails a --check list read from its input, so the
    ;; hash it prints is compared here.
    (let*-values ([(status output) (%run log "sha256sum" (list part) #f)]
                  [(printed) (utf8->string output)])
      (unless (and (eqv? status 0) (fx>= (string-length printed) 64)
                   (string-ci=? (%entry-sha256 entry) (substring printed 0 64)))
        (delete-file part #f)
        (%not-fetched (reason wrong-hash) (format "The download of ~a has the wrong SHA-256; see ~a" title (%shown log)))))
    (make-folders! folder)
    (if (%archive? entry)
        (let-values ([(status output) (%run log "tar" (list "-xf" part "-C" folder) #f)])
          (unless (eqv? status 0) (fail-with output))
          (delete-file part)
          (unless (file-exists? (%file-in folder entry))
            (%not-fetched (reason failed) (format "Downloading ~a failed: the archive holds no ~a" title (%archive-path entry)))))
        (let ([target (%file-in folder entry)])
          (rename-file part target)
          (when (%artifact-program a) (chmod target #o755))))))

(define (%fill-and-prune! name a entry folder)
  (let ([use (use-entry! 'downloads:fetch! folder (lambda (target) (%fill! name a entry target)))])
    (for-each (lambda (other) (prune-entry! other %delete-part!)) (%other-folders name a))
    use))

(define (%missing-tool entry)
  (find (lambda (tool) (not (processes:program-path tool)))
        (if (%archive? entry) '("curl" "sha256sum" "tar") '("curl" "sha256sum"))))

(define (%fetch name a entry choice)
  (let ([title (%artifact-title a)] [version (%artifact-version a)] [folder (%version-folder name a)])
    (let ([tool (%missing-tool entry)])
      (when tool
        (%not-fetched (reason no-tool) (format "Downloading ~a needs ~a, which is not on the PATH" title tool))))
    ;; A quit at the question declines the download, so each caller is
    ;; told so; raised on, it would end every caller waiting on this task.
    (when (and (eq? choice (missing ask))
               (not (guard (c [(cancelled? c) #f]) (ask:y-or-n? (%question name a entry)))))
      (%not-fetched (reason refused) (format "~a was not downloaded" title)))
    (hashtable-set! %downloading folder #t)
    (ask:message (format "Downloading ~a ~a…" title version))
    (let ([use (call-off-main (lambda () (%fill-and-prune! name a entry folder)))])
      (hashtable-set! %held folder use))
    (ask:message (format "Downloaded ~a ~a" title version))
    (%file-in folder entry)))

;; One task per missing version asks and fills, so callers share its
;; question and its download; a cancel of one caller ends only its own
;; wait. It hands its raise over rather than raising, so each caller
;; reports it, not the kernel.
(define (%start-fetch! name a entry choice)
  (let* ([folder (%version-folder name a)] [running (hashtable-ref %fetches folder #f)])
    (if (and running (not (eq? (task-state running) 'done)))
        (begin
          (when (hashtable-contains? %downloading folder)
            (ask:message (%sentence (format "~a ~a is still downloading" (%artifact-title a) (%artifact-version a)))))
          running)
        (let ([t (call-as-owner %self
                   (lambda ()
                     (spawn-task
                       (lambda (restore)
                         (guard (c [(not (cancelled? c)) (lambda () (raise c))])
                           (let ([found (%fetch name a entry choice)]) (lambda () found)))))))])
          (hashtable-delete! %downloading folder)
          (hashtable-set! %fetches folder t)
          t))))

(define (%fetching? name a)
  (let ([running (hashtable-ref %fetches (%version-folder name a) #f)])
    (and running (not (eq? (task-state running) 'done)))))

(define (%wait-for t)
  (let-values ([(how detail) (join-task t)])
    (if (eq? how 'returned)
        ((car detail))
        (raise (make-cancelled how)))))

(define (%entry-or-raise a)
  (or (%entry-of a)
      (%not-fetched (reason no-platform) (format "~a has no download for ~a" (%artifact-title a) (platform)))))

(define (fetch! name)
  (%check-main-thread 'downloads:fetch!)
  (let ([a (%artifact-of 'downloads:fetch! name)])
    (unless (current-task)
      (assertion-violation 'downloads:fetch! "not in a task"))
    (or (let ([program (%artifact-program a)]) (and program (processes:program-path program)))
        (path name)
        (let ([entry (%entry-or-raise a)] [choice (when-missing)])
          (when (and (eq? choice (missing never)) (not (%fetching? name a)))
            (%not-fetched (reason never) (format "~a is not downloaded; downloads:fetch fetches it" (%artifact-title a))))
          (%wait-for (%start-fetch! name a entry choice))))))

(define (%on-disk? name a)
  (let ([folder (%version-folder name a)])
    (or (entry-built? folder) (file-exists? (%part folder)))))

(define (%annotation name a)
  (let ([entry (%entry-of a)] [version (%artifact-version a)])
    (cond
      [(not entry) (format "~a, no download for ~a" version (platform))]
      [(entry-built? (%version-folder name a)) (format "~a, on disk" version)]
      [else (format "~a, ~a MB to fetch" version (%megabytes (%entry-size entry)))])))

(define (%defined)
  (filter (lambda (pair) (and (install-id? (car pair)) (artifact? (cdr pair)))) (tables:entries artifacts)))

(define (%read-artifact question keep?)
  (ask:choice question
    (map (lambda (pair) (vector (symbol->string (car pair)) (car pair) (%annotation (car pair) (cdr pair))))
         (filter (lambda (pair) (keep? (car pair) (cdr pair))) (%defined)))))

(define (%remove-version! folder)
  (call-off-main (lambda () (prune-entry! folder %delete-part!))))

(commands:define-command (fetch [name (%read-artifact "Download the artifact: " (lambda (name a) #t))] [again (commands:prefix-argument)])
  "Downloads the artifact NAME ahead of use, whatever downloads:when-missing says and whether or not its program is on the PATH; with a prefix argument, removes its version first and downloads it again."
  (let* ([a (%artifact-of 'downloads:fetch name)] [folder (%version-folder name a)]
         [named (format "~a ~a" (%artifact-title a) (%artifact-version a))])
    (cond
      [(and again (not (%remove-version! folder))) (ask:message (%sentence (format "~a is in use by a running Tuna" named)))]
      [(entry-built? folder) (ask:message (%sentence (format "~a is downloaded" named)))]
      [else
       (guard (c [(not-fetched? c) (ask:message (%sentence (condition-message c)))])
         (%wait-for (%start-fetch! name a (%entry-or-raise a) (missing always))))])))

(commands:define-command (remove [name (%read-artifact "Remove the artifact: " %on-disk?)])
  "Deletes the version of the artifact NAME on disk, unless a running Tuna uses it."
  (let* ([a (%artifact-of 'downloads:remove name)] [named (format "~a ~a" (%artifact-title a) (%artifact-version a))])
    (cond
      [(not (%on-disk? name a)) (ask:message (%sentence (format "~a is not downloaded" named)))]
      [(%remove-version! (%version-folder name a)) (ask:message (format "Removed ~a" named))]
      [else (ask:message (%sentence (format "~a is in use by a running Tuna" named)))])))

(define (%size path)
  (cond
    [(file-directory? path #f)
     (fold-left (lambda (total entry) (+ total (%size (string-append path "/" entry)))) 0 (directory-list path))]
    [(file-regular? path #f) (call-with-port (open-file-input-port path) port-length)]
    [else 0]))

(define (%remove-unused! kept)
  (let ([root (%downloads-folder)])
    (fold-left
      (lambda (removed name)
        (fold-left
          (lambda (removed version)
            (let ([folder (format "~a/~a/~a" root name version)])
              (if (member folder kept)
                  removed
                  (let ([size (+ (%size folder) (%size (%part folder)))])
                    (if (prune-entry! folder %delete-part!)
                        (cons (fx+ (car removed) 1) (+ (cdr removed) size))
                        removed)))))
          removed
          (%versions name)))
      (cons 0 0)
      (if (file-directory? root)
          (filter (lambda (entry) (file-directory? (string-append root "/" entry) #f)) (directory-list root))
          '()))))

(commands:define-command (remove-unused)
  "Deletes every downloaded version that no artifact of downloads:artifacts names and no running Tuna fills or uses."
  (let* ([kept (map (lambda (pair) (%version-folder (car pair) (cdr pair))) (%defined))]
         [removed (call-off-main (lambda () (%remove-unused! kept)))])
    (ask:message (format "Removed ~a unused download~:p, ~a MB" (car removed) (%megabytes (cdr removed))))))

#!tuna
(import (processes) (buffers) (files) (ask) (commands) (jobs) (hooks) (options) (saved))

(hooks:define-hook finders
  "Called with a folder ending in /; each entry returns the project holding it, or #f, and projects:find takes the first project returned.")

(options:define-option merge-submodules? #t boolean?
  "Whether a git submodule belongs to the project of the repository holding it, for finding and for listing.")

(options:define-option extra-root-markers '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (name)
                    (and (string? name) (fx> (string-length name) 0) (not (member name '("." "..")))
                         (not (memv #\/ (string->list name)))))
                  v)))
  "File names, beside the version-control ones, whose presence makes a folder a project's root.")

(define (%pattern-parts-valid? parts)
  (for-all (lambda (part) (not (member part '("" "." "..")))) parts))

;; find writes no path with an empty, . or .. part after its leading ., so
;; such a pattern would match nothing; a pattern starting with / is
;; gitignore's anchor, which here is ./.
(define (%patterns? v)
  (and (list? v)
       (for-all
         (lambda (pattern)
           (and (string? pattern) (fx> (string-length pattern) 0) (not (char=? (string-ref pattern 0) #\/))
                (let* ([n (string-length pattern)]
                       [from (if (and (fx>= n 2) (string=? (substring pattern 0 2) "./")) 2 0)]
                       [to (if (and (fx> n from) (char=? (string-ref pattern (fx- n 1)) #\/)) (fx- n 1) n)])
                  (and (fx< from to)
                       (%pattern-parts-valid? (%split-on-slash (substring pattern from to)))))))
         v)))

(define (%split-on-slash text)
  (let loop ([i 0] [from 0] [acc '()])
    (cond
      [(fx= i (string-length text)) (reverse (cons (substring text from i) acc))]
      [(char=? (string-ref text i) #\/) (loop (fx+ i 1) (fx+ i 1) (cons (substring text from i) acc))]
      [else (loop (fx+ i 1) from acc)])))

(options:define-option ignores
  (list "SCCS/" "RCS/" "CVS/" "MCVS/" ".src/" ".svn/" ".git/" ".hg/" ".bzr/" "_MTN/" "_darcs/" "{arch}/" ".repo/" ".jj/"
        ".#*" "*.o" "*~" "*.bin" "*.lbin" "*.so" "*.a" "*.ln" "*.blg" "*.bbl" "*.elc" "*.lof" "*.glo" "*.idx" "*.lot"
        "*.fmt" "*.tfm" "*.class" "*.fas" "*.lib" "*.mem" "*.x86f" "*.sparcf" "*.dfsl" "*.pfsl" "*.d64fsl" "*.p64fsl"
        "*.lx64fsl" "*.lx32fsl" "*.dx64fsl" "*.dx32fsl" "*.fx64fsl" "*.fx32fsl" "*.sx64fsl" "*.sx32fsl" "*.wx64fsl"
        "*.wx32fsl" "*.fasl" "*.ufsl" "*.fsl" "*.dxl" "*.lo" "*.la" "*.gmo" "*.mo" "*.toc" "*.aux" "*.cp" "*.fn" "*.ky"
        "*.pg" "*.tp" "*.vr" "*.cps" "*.fns" "*.kys" "*.pgs" "*.tps" "*.vrs" "*.pyc" "*.pyo")
  %patterns?
  "What projects:list-with-find leaves out: find glob patterns, a folder's ending in /, one anchored at the root starting with ./.")

(options:define-option include-untracked? #t boolean?
  "Whether projects:list-with-git lists the files git does not track and no ignore file names.")

(options:define-option extra-ignores '()
  %patterns?
  "What both listers leave out beside the repository's ignore files and projects:ignores: glob patterns as projects:ignores takes them, matched against each path from the root.")

(define-record-type (%project %make-project project?)
  (sealed #t)
  (fields root lister name))

(module %internals (absolute? with-slash folder-name starts-with? version-control-markers search backend merged check-lister
                    git-listing find-listing last-slash)

  (define (absolute? v) (and (string? v) (fx> (string-length v) 0) (char=? (string-ref v 0) #\/)))

  (define (with-slash folder)
    (let ([n (string-length folder)])
      (if (char=? (string-ref folder (fx- n 1)) #\/) folder (string-append folder "/"))))

  (define (last-slash text before)
    (let loop ([i (fx- before 1)])
      (cond
        [(fx< i 0) #f]
        [(char=? (string-ref text i) #\/) i]
        [else (loop (fx- i 1))])))

  (define (folder-name folder)
    (let ([end (fx- (string-length folder) 1)])
      (let loop ([i (fx- end 1)])
        (if (or (fx< i 0) (char=? (string-ref folder i) #\/))
            (substring folder (fx+ i 1) end)
            (loop (fx- i 1))))))

  (define (starts-with? s part at)
    (let ([n (string-length part)])
      (and (fx<= (fx+ at n) (string-length s))
           (let loop ([i 0])
             (or (fx= i n)
                 (and (char=? (string-ref s (fx+ at i)) (string-ref part i)) (loop (fx+ i 1))))))))

  (define (index-of s part from)
    (let loop ([i from])
      (and (fx<= (fx+ i (string-length part)) (string-length s))
           (if (starts-with? s part i) i (loop (fx+ i 1))))))

  (define (parent folder)
    (let loop ([i (fx- (string-length folder) 2)])
      (cond
        [(fx< i 0) "/"]
        [(char=? (string-ref folder i) #\/) (substring folder 0 (fx+ i 1))]
        [else (loop (fx- i 1))])))

  (define (home)
    (let ([h (getenv "HOME")])
      (if (absolute? h) (with-slash h) "/")))

  ;; A repository of / or /home would otherwise hold every folder in the
  ;; home folder, and looking in /net/ or /afs/ can mount a network folder.
  (define (walk folder found?)
    (let ([stop (home)])
      (let loop ([dir folder])
        (cond
          [(member dir '("/net/" "/afs/")) #f]
          [(found? dir) dir]
          [(or (string=? dir "/") (string=? dir stop)) #f]
          [else (loop (parent dir))]))))

  (define (holds? dir name) (file-exists? (string-append dir name) #f))

  (define version-control-markers '(".svn" ".bzr" ".git" ".hg"))

  (define (search folder markers)
    (walk folder (lambda (dir) (exists (lambda (marker) (holds? dir marker)) markers))))

  (define (backend root)
    (exists (lambda (marker) (and (holds? root marker) marker)) version-control-markers))

  ;; A worktree's .git file points into .git/worktrees/ alone, so a
  ;; worktree stays a project of its own.
  (define (gitdir-into-modules? line)
    (and (starts-with? line "gitdir: " 0)
         (let loop ([i 9])
           (and (fx<= (fx+ i 6) (string-length line))
                (or (and (starts-with? line "/.git/" i)
                         (or (starts-with? line "modules/" (fx+ i 6))
                             (and (starts-with? line "worktrees/" (fx+ i 6))
                                  (index-of line "modules/" (fx+ i 16)))))
                    (loop (fx+ i 1)))))))

  (define (submodule? root)
    (let ([git (string-append root ".git")])
      (and (not (file-directory? git))
           (let ([line (guard (c [(i/o-error? c) #f]) (call-with-input-file git get-line))])
             (and (string? line) (gitdir-into-modules? line))))))

  (define (merged root merge?)
    (let loop ([root root])
      (cond
        [(not (and merge? (submodule? root))) root]
        [(string=? root "/") #f]
        [(walk (parent root) (lambda (dir) (holds? dir ".git"))) => loop]
        [else #f])))

  (define (repository-top folder)
    (let loop ([dir folder])
      (cond
        [(holds? dir ".git") dir]
        [(string=? dir "/") folder]
        [else (loop (parent dir))])))

  (define (skip-blanks line i)
    (if (and (fx< i (string-length line)) (memv (string-ref line i) '(#\space #\tab))) (skip-blanks line (fx+ i 1)) i))

  (define (skip-spaces line i)
    (if (and (fx< i (string-length line)) (char=? (string-ref line i) #\space)) (skip-spaces line (fx+ i 1)) i))

  (define (gitmodule-path line)
    (let ([i (skip-blanks line 0)])
      (and (starts-with? line "path" i)
           (let ([i (skip-spaces line (fx+ i 4))])
             (and (fx< i (string-length line))
                  (char=? (string-ref line i) #\=)
                  (let ([i (skip-spaces line (fx+ i 1))])
                    (and (fx< i (string-length line)) (substring line i (string-length line)))))))))

  ;; .gitmodules names paths from the repository's top, which a root found
  ;; by an extra marker inside the repository is not.
  (define (gitmodule-paths folder)
    (let* ([top (repository-top folder)]
           [under (substring folder (string-length top) (string-length folder))]
           [paths (guard (c [(i/o-error? c) '()])
                    (call-with-input-file (string-append top ".gitmodules")
                      (lambda (p)
                        (let loop ([acc '()])
                          (let ([line (get-line p)])
                            (cond
                              [(eof-object? line) (reverse acc)]
                              [(gitmodule-path line) => (lambda (path) (loop (cons path acc)))]
                              [else (loop acc)]))))))])
      (fold-right
        (lambda (path acc)
          (if (and (starts-with? path under 0) (fx> (string-length path) (string-length under)))
              (cons (substring path (string-length under) (string-length path)) acc)
              acc))
        '() paths)))

  (define-record-type run (fields program arguments directory path-of))

  (define (listing runs on-files)
    (let ([left (length runs)] [stopped? #f] [started '()])
      (define (start! run)
        (let* ([found '()] [path-of (run-path-of run)] [process #f]
               [receive! (processes:line-receiver
                           (lambda (line end)
                             (unless (eof-object? line)
                               (let ([path (path-of line)])
                                 (when path (set! found (cons path found))))))
                           (char->integer #\nul))])
          (set! process
            (processes:start (run-program run) (run-arguments run)
              (lambda (bytes end)
                (unless stopped?
                  (receive! bytes end)
                  (unless (null? found)
                    (let ([files (list->vector (reverse found))])
                      (set! found '())
                      (on-files files)))))
              (lambda (status)
                (unless stopped?
                  (when (fixnum? status) (processes:report-error-output process 'projects:list-files))
                  (set! left (fx- left 1))
                  (when (fx= left 0) (on-files (eof-object)))))
              (processes:options [directory (run-directory run)] [separate-stderr #t] [query-on-exit #f])))
          (processes:close-input! process)
          (set! started (cons process started))))
      (for-each start! runs)
      (lambda ()
        (unless stopped?
          (set! stopped? #t)
          (for-each processes:stop! started)))))

  (define (check-lister who folder on-files)
    (unless (absolute? folder)
      (assertion-violation who "not an absolute path" folder))
    (unless (procedure? on-files)
      (assertion-violation who "not a procedure" on-files)))

  ;; A merged submodule's program lists paths from its own folder, so it
  ;; is given the patterns as they apply under its prefix.
  (define (git-runs folder prefix merge? arguments-for)
    (let* ([arguments (arguments-for prefix)]
           [submodules (if arguments (gitmodule-paths folder) '())]
           [left-out (let ([t (make-hashtable string-hash string=?)])
                       (for-each (lambda (path) (hashtable-set! t path #t)) submodules)
                       t)])
      (if (not arguments)
          '()
      (cons (make-run "git" arguments folder
              (lambda (path)
                (let ([n (string-length path)])
                  (and (fx> n 0)
                       (not (char=? (string-ref path (fx- n 1)) #\/))
                       (not (hashtable-contains? left-out path))
                       (if (string=? prefix "") path (string-append prefix path))))))
            (if merge?
                (fold-right
                  (lambda (path acc)
                    (let ([sub (string-append folder path "/")] [sub-prefix (string-append prefix path "/")])
                      (if (file-directory? sub)
                          (append (git-runs sub sub-prefix merge? arguments-for) acc)
                          acc)))
                  '() submodules)
                '())))))

  (define (version-numbers line)
    (let ([at (index-of line "git version " 0)])
      (let loop ([i (if at (fx+ at 12) (string-length line))] [n #f] [numbers '()])
        (let ([c (and (fx< i (string-length line)) (string-ref line i))])
          (cond
            [(and c (char<=? #\0 c #\9))
             (loop (fx+ i 1) (+ (* (or n 0) 10) (fx- (char->integer c) (char->integer #\0))) numbers)]
            [(and n (eqv? c #\.)) (loop (fx+ i 1) #f (cons n numbers))]
            [else (let ([numbers (reverse (if n (cons n numbers) numbers))])
                    (if (null? numbers) '(0) numbers))])))))

  (define (at-least? version minimum)
    (cond
      [(null? minimum) #t]
      [else
       (let ([v (if (null? version) 0 (car version))])
         (cond
           [(> v (car minimum)) #t]
           [(< v (car minimum)) #f]
           [else (at-least? (if (null? version) '() (cdr version)) (cdr minimum))]))]))

  ;; A class's items as fnmatch reads them: a ] first is one of its
  ;; characters, \ takes the next as it is, and [:name:] is a named set,
  ;; whose ] closes nothing.
  (define (class-items pattern open)
    (let* ([n (string-length pattern)]
           [negated? (and (fx< open n) (memv (string-ref pattern open) '(#\! #\^)))]
           [first (if negated? (fx+ open 1) open)])
      (define (named-end i)
        (and (fx< (fx+ i 1) n) (char=? (string-ref pattern i) #\[) (char=? (string-ref pattern (fx+ i 1)) #\:)
             (let loop ([j (fx+ i 2)])
               (cond
                 [(fx>= (fx+ j 1) n) #f]
                 [(and (char=? (string-ref pattern j) #\:) (char=? (string-ref pattern (fx+ j 1)) #\])) j]
                 [(char-alphabetic? (string-ref pattern j)) (loop (fx+ j 1))]
                 [else #f]))))
      (define (one-char i)
        (cond
          [(fx>= i n) (values #f i)]
          [(and (char=? (string-ref pattern i) #\\) (fx< (fx+ i 1) n)) (values (string-ref pattern (fx+ i 1)) (fx+ i 2))]
          [else (values (string-ref pattern i) (fx+ i 1))]))
      (let loop ([i first] [items '()])
        (cond
          [(fx>= i n) (values #f #f #f)]
          [(and (char=? (string-ref pattern i) #\]) (fx> i first)) (values i negated? (reverse items))]
          [(named-end i)
           => (lambda (end) (loop (fx+ end 2) (cons (named-set (substring pattern (fx+ i 2) end)) items)))]
          [else
           (let-values ([(c next) (one-char i)])
             (if (and (fx< (fx+ next 1) n) (char=? (string-ref pattern next) #\-) (not (char=? (string-ref pattern (fx+ next 1)) #\])))
                 (let-values ([(last after) (one-char (fx+ next 1))])
                   (loop after (cons (lambda (x) (char<=? c x last)) items)))
                 (loop next (cons (lambda (x) (char=? x c)) items))))]))))

  (define (named-set name)
    (cond
      [(assoc name `(("alpha" . ,char-alphabetic?) ("digit" . ,(lambda (c) (char<=? #\0 c #\9)))
                     ("alnum" . ,(lambda (c) (or (char-alphabetic? c) (char<=? #\0 c #\9))))
                     ("upper" . ,char-upper-case?) ("lower" . ,char-lower-case?) ("space" . ,char-whitespace?)
                     ("blank" . ,(lambda (c) (memv c '(#\space #\tab))))
                     ("xdigit" . ,(lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f) (char<=? #\A c #\F))))
                     ("punct" . ,(lambda (c) (and (char<=? #\! c #\~) (not (char-alphabetic? c)) (not (char<=? #\0 c #\9)))))
                     ("cntrl" . ,(lambda (c) (char<? c #\space)))
                     ("graph" . ,(lambda (c) (char<? #\space c #\delete)))
                     ("print" . ,(lambda (c) (char<=? #\space c #\~)))))
       => cdr]
      [else (lambda (c) #f)]))

  ;; A [ that opens no class is itself to find and fnmatch, and no match
  ;; to git's wildmatch, so git is given \[.
  (define (glob-tokens pattern)
    (let ([n (string-length pattern)])
      (let loop ([i 0] [acc '()])
        (if (fx= i n)
            (list->vector (reverse acc))
            (let ([c (string-ref pattern i)])
              (cond
                [(char=? c #\*) (loop (fx+ i 1) (cons (list 'many "*" i) acc))]
                [(char=? c #\?) (loop (fx+ i 1) (cons (list 'any "?" i) acc))]
                [(char=? c #\[)
                 (let-values ([(close negated? items) (class-items pattern (fx+ i 1))])
                   (if close
                       (loop (fx+ close 1)
                             (cons (list (lambda (x) (let ([in? (exists (lambda (item) (item x)) items)]) (if negated? (not in?) in?)))
                                         (substring pattern i (fx+ close 1)) i)
                                   acc))
                       (loop (fx+ i 1) (cons (list #\[ "\\[" i) acc))))]
                [(and (char=? c #\\) (fx< (fx+ i 1) n))
                 (loop (fx+ i 2) (cons (list (string-ref pattern (fx+ i 1)) (substring pattern i (fx+ i 2)) i) acc))]
                [else (loop (fx+ i 1) (cons (list c (string c) i) acc))]))))))

  (define (token-kind tokens i) (car (vector-ref tokens i)))

  (define (many? tokens i) (and (fx< i (vector-length tokens)) (eq? (token-kind tokens i) 'many)))

  (define (closure tokens states)
    (let loop ([states states] [acc '()])
      (cond
        [(null? states) acc]
        [(memv (car states) acc) (loop (cdr states) acc)]
        [(many? tokens (car states)) (loop (cons (fx+ (car states) 1) (cdr states)) (cons (car states) acc))]
        [else (loop (cdr states) (cons (car states) acc))])))

  ;; A * matches any characters, / included, as find's -path and git's
  ;; pathspecs without glob magic match, so the two listers agree.
  (define (step tokens states c)
    (fold-left
      (lambda (acc i)
        (if (fx= i (vector-length tokens))
            acc
            (let ([kind (token-kind tokens i)])
              (cond
                [(eq? kind 'many) (if (memv i acc) acc (cons i acc))]
                [(or (eq? kind 'any) (if (char? kind) (char=? kind c) (and (procedure? kind) (kind c))))
                 (if (memv (fx+ i 1) acc) acc (cons (fx+ i 1) acc))]
                [else acc]))))
      '() (closure tokens states)))

  (define (states-after tokens text)
    (let loop ([i 0] [states '(0)])
      (if (or (null? states) (fx= i (string-length text)))
          states
          (loop (fx+ i 1) (step tokens states (string-ref text i))))))

  (define (glob-matches? tokens text)
    (and (memv (vector-length tokens) (closure tokens (states-after tokens text))) #t))

  (define (folder-and-above folder)
    (let loop ([i (string-length folder)] [acc '()])
      (let ([acc (cons (substring folder 0 i) acc)])
        (cond
          [(last-slash folder i) => (lambda (slash) (if (fx= slash 1) (cons "." acc) (loop slash acc)))]
          [else acc]))))

  ;; A part of nothing, . or .. written out matches no path find gives,
  ;; and git would read it as a path: a leading / ends the program, and
  ;; it folds // and resolves . and .., so such a remainder is dropped.
  (define (path-like? tokens from)
    (let loop ([i from] [part '()])
      (let ([end? (fx= i (vector-length tokens))])
        (if (or end? (eqv? (token-kind tokens i) #\/))
            (or (null? part) (equal? part '(#\.)) (equal? part '(#\. #\.))
                (and (not end?) (loop (fx+ i 1) '())))
            (loop (fx+ i 1) (and part (let ([k (token-kind tokens i)]) (and (char? k) (append part (list k))))))))))

  ;; folder is written as find writes it, ./libs/lib or the root's ., since
  ;; the patterns are find's; a pattern that matches it or a folder above
  ;; it gives #f, as find prunes there.
  (define (remainders pattern folder)
    (let ([tokens (glob-tokens pattern)])
      (and (not (exists (lambda (f) (glob-matches? tokens f)) (folder-and-above folder)))
           (map (lambda (from)
                  (let loop ([i from] [text ""])
                    (if (fx= i (vector-length tokens)) text (loop (fx+ i 1) (string-append text (cadr (vector-ref tokens i)))))))
                (filter (lambda (i) (and (fx< i (vector-length tokens)) (not (path-like? tokens i))))
                        (list-sort fx< (states-after tokens (string-append folder "/"))))))))

  ;; find prunes a folder a pattern matches, so each remainder also
  ;; leaves out what is under a folder it matches. A pathspec without top
  ;; magic is relative to the folder git runs in, which is the root even
  ;; where a marker puts it below the repository's top.
  (define (pathspecs patterns prefix)
    (let ([folder (if (string=? prefix "") "." (string-append "./" (substring prefix 0 (fx- (string-length prefix) 1))))])
      (let loop ([patterns patterns] [acc '()])
        (cond
          [(null? patterns) (reverse acc)]
          [(remainders (car patterns) folder)
           => (lambda (rest)
                (loop (cdr patterns)
                      (fold-left (lambda (acc r) (cons* (string-append ":(exclude)" r "/*") (string-append ":(exclude)" r) acc))
                                 acc rest)))]
          [(string=? prefix "") (list ":(exclude)*")]
          [else #f]))))

  ;; An older git refuses an option it does not know. Git before 2.13
  ;; refuses exclusions unless a pathspec names what they exclude from.
  (define (ls-files-arguments version untracked? specs)
    (append '("ls-files" "-z" "-c")
            (if untracked? '("-o") '())
            '("--exclude-standard")
            (if (at-least? version '(2 31)) '("--deduplicate") '())
            (if (at-least? version '(2 35)) '("--sparse") '())
            (if (null? specs) '() (cons* "--" "." specs))))

  (define git-version #f)

  (define (git-listing folder merge? untracked? ignores on-files)
    (define (start-listing)
      (listing (git-runs folder "" merge?
                 (lambda (prefix)
                   (let ([specs (pathspecs (map find-pattern ignores) prefix)])
                     (and specs (ls-files-arguments git-version untracked? specs)))))
               on-files))
    (if git-version
        (start-listing)
        (let* ([stopped? #f] [stop-listing #f] [line #f]
               [probe (processes:start "git" '("version")
                        (processes:line-receiver
                          (lambda (text end)
                            (unless (or line (eof-object? text))
                              (set! line text))))
                        (lambda (status)
                          (unless stopped?
                            (cond
                              [(fixnum? status)
                               (unless git-version
                                 (set! git-version (version-numbers (or line ""))))
                               (set! stop-listing (start-listing))]
                              [else (on-files (eof-object))])))
                        (processes:options [query-on-exit #f]))])
          (processes:close-input! probe)
          (lambda ()
            (unless stopped?
              (set! stopped? #t)
              (if stop-listing (stop-listing) (processes:stop! probe)))))))

  (define (find-pattern ignore)
    (let ([pattern (if (char=? (string-ref ignore (fx- (string-length ignore) 1)) #\/) (string-append ignore "*") ignore)])
      (if (or (starts-with? pattern "./" 0) (starts-with? pattern "*" 0)) pattern (string-append "*/" pattern))))

  ;; A [ that opens no class goes to find as \[, as to git, which BSD
  ;; find's fnmatch reads as GNU's reads the [ alone.
  (define (escaped-brackets pattern)
    (apply string-append (map cadr (vector->list (glob-tokens pattern)))))

  (define (find-arguments patterns)
    (append '(".")
            (if (null? patterns)
                '()
                (append '("(") (cdr (apply append (map (lambda (p) (list "-o" "-path" (escaped-brackets (find-pattern p)))) patterns)))
                        '(")" "-prune" "-o")))
            ;; A link counts only when it names a file: GNU find's -xtype f
            ;; says so in one test, which BSD find lacks.
            '("(" "-type" "f" "-o" "-type" "l" "-exec" "test" "-f" "{}" ";" ")" "-print0")))

  (define (find-listing folder patterns on-files)
    (listing (list (make-run "find" (find-arguments patterns) folder
                     (lambda (path)
                       (and (fx> (string-length path) 2) (starts-with? path "./" 0)
                            (substring path 2 (string-length path))))))
             on-files)))

(import %internals)

(define (find folder)
  (unless (absolute? folder)
    (assertion-violation 'projects:find "not an absolute path" folder))
  (let ([folder (with-slash folder)])
    (exists (lambda (entry)
              (let ([answer (entry folder)])
                (unless (or (not answer) (project? answer))
                  (assertion-violation 'projects:find "a finder answered neither a project nor #f" answer))
                answer))
            (hooks:entries finders))))

(define (find-marked folder names)
  (unless (absolute? folder)
    (assertion-violation 'projects:find-marked "not an absolute path" folder))
  (unless (and (list? names) (for-all (lambda (n) (and (string? n) (fx> (string-length n) 0) (not (memv #\/ (string->list n))))) names))
    (assertion-violation 'projects:find-marked "not a list of file names" names))
  (search (with-slash folder) names))

(define (try-vc folder)
  (unless (absolute? folder)
    (assertion-violation 'projects:try-vc "not an absolute path" folder))
  (let* ([merge? (merge-submodules?)]
         [top (find-marked folder (append version-control-markers (extra-root-markers)))]
         [vc (and top (backend top))])
    (cond
      [(not top) #f]
      [(not vc)
       (let* ([vc-top (search top version-control-markers)]
              [vc (and vc-top (backend vc-top))])
         (make-project top (if (and (equal? vc ".git") (merged vc-top merge?)) list-with-git list-with-find)))]
      [(string=? vc ".git")
       (let ([top (merged top merge?)])
         (and top (make-project top list-with-git)))]
      [else (make-project top list-with-find)])))

(define make-project
  (case-lambda
    [(root lister)
     (unless (absolute? root)
       (assertion-violation 'projects:make-project "not an absolute path" root))
     (make-project root lister (folder-name (with-slash root)))]
    [(root lister name)
     (unless (absolute? root)
       (assertion-violation 'projects:make-project "not an absolute path" root))
     (unless (procedure? lister)
       (assertion-violation 'projects:make-project "not a procedure" lister))
     (unless (string? name)
       (assertion-violation 'projects:make-project "not a string" name))
     (%make-project (with-slash root) lister name)]))

(define (root project)
  (unless (project? project)
    (assertion-violation 'projects:root "not a project" project))
  (%project-root project))

(saved:define-saved known-roots '()
  (lambda (v) (and (list? v) (for-all (lambda (root) (and (absolute? root) (string=? root (with-slash root)))) v))))

(hooks:define-hook known-excluded
  "Called with a project before projects:remember! records its root; an entry that returns true keeps it out.")

(define (remember! project)
  (unless (project? project)
    (assertion-violation 'projects:remember! "not a project" project))
  (unless (exists (lambda (entry) (entry project)) (hooks:entries known-excluded))
    (let ([root (%project-root project)])
      (saved:set! known-roots (cons root (remove root (known-roots)))))))

(define (forget! root)
  (unless (absolute? root)
    (assertion-violation 'projects:forget! "not an absolute path" root))
  (saved:set! known-roots (remove (with-slash root) (known-roots))))

(define (%forget-saying! root message)
  (when (member root (known-roots))
    (forget! root)
    (ask:message (format message (files:abbreviated-path root)))))

(define (%forget-known! root) (%forget-saying! root "Project ~a removed from known projects"))

(define (%remembered project)
  (remember! project)
  project)

(define (find-or-ask folder)
  (unless (absolute? folder)
    (assertion-violation 'projects:find-or-ask "not an absolute path" folder))
  (cond
    [(find folder) => %remembered]
    [else
     (let* ([folder (with-slash folder)]
            [chosen (files:expanded-path (ask:file-name "Project folder: " folder) folder)])
       (unless (file-directory? chosen)
         (errorf 'projects:find-or-ask "~a is not a folder" (files:abbreviated-path chosen)))
       (cond
         [(find chosen) => %remembered]
         [else
          (let ([project (make-project chosen list-with-find)])
            (%forget-saying! (%project-root project) "Project ~a not found; removed from list")
            project)]))]))

(define (%read-known-root)
  (let ([roots (known-roots)])
    (when (null? roots)
      (error 'projects:forget-project "no project is known"))
    (ask:choice "Forget project: " (map (lambda (root) (cons (files:abbreviated-path root) root)) roots))))

(commands:define-command (forget-project [root (%read-known-root)])
  "Removes ROOT, read from projects:known-roots, from that list, and says so."
  (unless (absolute? root)
    (assertion-violation 'projects:forget-project "not an absolute path" root))
  (%forget-known! (with-slash root)))

(define %self (current-owner))

(jobs:define-worker (%missing-folders roots emit)
  (emit (remp file-directory? roots)))

(commands:define-command (cleanup-known)
  "Removes the roots of projects:known-roots that a job finds are no longer folders, saying so for each."
  (call-as-owner %self
    (lambda ()
      (jobs:start %missing-folders (known-roots)
        (lambda (gone)
          (for-each %forget-known! gone)))))
  (void))

(define (make-folder-collector)
  (let ([seen (make-hashtable string-hash string=?)])
    (lambda (paths)
      (unless (and (vector? paths) (for-all string? (vector->list paths)))
        (assertion-violation 'projects:make-folder-collector "not a vector of paths" paths))
      ;; A folder is seen only with every folder above it, so the walk up
      ;; from a path ends at the first folder seen.
      (let ([found '()])
        (vector-for-each
          (lambda (path)
            (let walk ([slash (last-slash path (string-length path))])
              (when slash
                (let ([folder (substring path 0 (fx+ slash 1))])
                  (unless (hashtable-contains? seen folder)
                    (hashtable-set! seen folder #t)
                    (set! found (cons folder found))
                    (walk (last-slash path slash)))))))
          paths)
        (list->vector found)))))

(define (name project)
  (unless (project? project)
    (assertion-violation 'projects:name "not a project" project))
  (%project-name project))

(define (%holds-folder? project folder)
  (let ([root (%project-root project)] [folder (with-slash folder)])
    (and (starts-with? folder root 0)
         (let ([found (find folder)])
           (or (not found) (string=? (%project-root found) root))))))

(define (holds-folder? project folder)
  (unless (project? project)
    (assertion-violation 'projects:holds-folder? "not a project" project))
  (unless (absolute? folder)
    (assertion-violation 'projects:holds-folder? "not an absolute path" folder))
  (%holds-folder? project folder))

(define (buffers project)
  (unless (project? project)
    (assertion-violation 'projects:buffers "not a project" project))
  (filter (lambda (b) (%holds-folder? project (files:directory b))) (buffers:all)))

(define (list-files project on-files)
  (unless (project? project)
    (assertion-violation 'projects:list-files "not a project" project))
  (unless (procedure? on-files)
    (assertion-violation 'projects:list-files "not a procedure" on-files))
  (let ([stop ((%project-lister project) (%project-root project) on-files)])
    (unless (procedure? stop)
      (assertion-violation 'projects:list-files "a lister returned what is not a procedure" stop))
    stop))

(define (list-with-git folder on-files)
  (check-lister 'projects:list-with-git folder on-files)
  (git-listing (with-slash folder) (merge-submodules?) (include-untracked?) (extra-ignores) on-files))

(define (list-with-find folder on-files)
  (check-lister 'projects:list-with-find folder on-files)
  (find-listing (with-slash folder) (append (ignores) (extra-ignores)) on-files))

(hooks:add! finders try-vc 10)

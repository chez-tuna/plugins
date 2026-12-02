#!tuna
(import (tables))

(define-enumeration kind (github gitlab forgejo gitea sourcehut bitbucket) %kinds)

(define (%kind? v) (and (memq v (enum-set->list (enum-set-universe (%kinds)))) #t))

(define-record-type (%forge %make-forge forge?)
  (sealed #t)
  (fields kind hosts base))

(define (forge kind hosts base)
  (unless (%kind? kind) (assertion-violation 'forges:forge "not a forges:kind" kind))
  (unless (and (list? hosts) (for-all string? hosts)) (assertion-violation 'forges:forge "not a list of host names" hosts))
  (unless (or (not base) (string? base)) (assertion-violation 'forges:forge "not a string or #f" base))
  (%make-forge kind hosts base))

(define (forge-kind f) (unless (forge? f) (assertion-violation 'forges:forge-kind "not a forge" f)) (%forge-kind f))
(define (forge-hosts f) (unless (forge? f) (assertion-violation 'forges:forge-hosts "not a forge" f)) (%forge-hosts f))
(define (forge-base f) (unless (forge? f) (assertion-violation 'forges:forge-base "not a forge" f)) (%forge-base f))

(tables:define-table forges
  "Maps a name to a forges:forge: the forge's kind, the host names its remotes use, and its web base, or #f for https://HOST.")

(define-record-type (%remote %make-remote remote?)
  (sealed #t)
  (fields host path))

(define (remote-host r) (unless (remote? r) (assertion-violation 'forges:remote-host "not a remote" r)) (%remote-host r))
(define (remote-path r) (unless (remote? r) (assertion-violation 'forges:remote-path "not a remote" r)) (%remote-path r))

(define-record-type (%revision %make-revision revision?)
  (sealed #t)
  (fields commit branch))

(define (revision commit branch)
  (unless (string? commit) (assertion-violation 'forges:revision "not a string" commit))
  (unless (or (not branch) (string? branch)) (assertion-violation 'forges:revision "not a string or #f" branch))
  (%make-revision commit branch))

(define (revision-commit r) (unless (revision? r) (assertion-violation 'forges:revision-commit "not a revision" r)) (%revision-commit r))
(define (revision-branch r) (unless (revision? r) (assertion-violation 'forges:revision-branch "not a revision" r)) (%revision-branch r))

(define (%index-of s c from)
  (let loop ([i from])
    (cond
      [(fx= i (string-length s)) #f]
      [(char=? (string-ref s i) c) i]
      [else (loop (fx+ i 1))])))

(define (%after-prefix s prefix)
  (let ([n (string-length prefix)])
    (and (fx<= n (string-length s)) (string-ci=? prefix (substring s 0 n)) (substring s n (string-length s)))))

(define (%without-suffix s suffix)
  (let ([n (string-length s)] [m (string-length suffix)])
    (if (and (fx>= n m) (string=? suffix (substring s (fx- n m) n))) (substring s 0 (fx- n m)) s)))

(define (%trimmed-path p)
  (let* ([p (%without-suffix p "/")] [p (%without-suffix p ".git")])
    (if (and (fx> (string-length p) 0) (char=? (string-ref p 0) #\/)) (substring p 1 (string-length p)) p)))

(define (%make-remote-from host path)
  (let ([path (%trimmed-path path)])
    (and (fx> (string-length host) 0) (fx> (string-length path) 0) (%make-remote (string-downcase host) path))))

(define (%authority-remote rest)
  (let* ([slash (or (%index-of rest #\/ 0) (string-length rest))]
         [authority (substring rest 0 slash)]
         [at (let loop ([i (fx- (string-length authority) 1)])
               (cond [(fx< i 0) #f] [(char=? (string-ref authority i) #\@) i] [else (loop (fx- i 1))]))]
         [host-port (if at (substring authority (fx+ at 1) (string-length authority)) authority)]
         [colon (%index-of host-port #\: 0)])
    (%make-remote-from (if colon (substring host-port 0 colon) host-port) (substring rest slash (string-length rest)))))

;; git's scp-like form, [USER@]HOST:PATH, has a colon before any slash.
(define (%scp-remote url)
  (let ([colon (%index-of url #\: 0)] [slash (%index-of url #\/ 0)])
    (and colon (or (not slash) (fx< colon slash))
         (let* ([authority (substring url 0 colon)]
                [at (%index-of authority #\@ 0)])
           (%make-remote-from (if at (substring authority (fx+ at 1) (string-length authority)) authority)
                              (substring url (fx+ colon 1) (string-length url)))))))

(define (parse-remote url)
  (unless (string? url) (assertion-violation 'forges:parse-remote "not a string" url))
  (cond
    [(exists (lambda (scheme) (%after-prefix url scheme)) '("https://" "http://" "ssh://" "git+ssh://" "git://"))
     => %authority-remote]
    [(%index-of url #\: 0)
     => (lambda (colon)
          (and (not (and (fx< (fx+ colon 2) (string-length url)) (string=? "//" (substring url (fx+ colon 1) (fx+ colon 3)))))
               (%scp-remote url)))]
    [else #f]))

(define %keywords
  `(("github" . ,(kind github)) ("gitlab" . ,(kind gitlab)) ("gitea" . ,(kind gitea)) ("forgejo" . ,(kind forgejo))
    ("codeberg" . ,(kind forgejo)) ("sourcehut" . ,(kind sourcehut)) ("bitbucket" . ,(kind bitbucket))))

(define (%contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (and (fx<= (fx+ i m) n) (or (string=? part (substring s i (fx+ i m))) (loop (fx+ i 1)))))))

(define (forge-for remote)
  (unless (remote? remote) (assertion-violation 'forges:forge-for "not a remote" remote))
  (let ([host (%remote-host remote)] [all (map cdr (tables:entries forges))])
    (or (find (lambda (f) (member host (%forge-hosts f))) all)
        (let ([k (find (lambda (k) (%contains? host (car k))) %keywords)])
          (and k (%make-forge (cdr k) (list host) #f))))))

(define (%forge-of who remote)
  (unless (remote? remote) (assertion-violation who "not a remote" remote))
  (or (forge-for remote)
      (error who (string-append "No forge known for " (%remote-host remote) "; add it to forges:forges"))))

(define (%base f remote)
  (string-append (or (%forge-base f) (string-append "https://" (%remote-host remote))) "/" (%remote-path remote)))

;; A path or a branch may hold #, ? or a space, which would end or break
;; the address.
(define (%encoded s)
  (let ([bytes (string->utf8 s)])
    (apply string-append
      (map (lambda (b)
             (if (or (fx<= 97 b 122) (fx<= 65 b 90) (fx<= 48 b 57) (memv b '(45 46 95 126 47)))
                 (string (integer->char b))
                 (string-append "%" (string-upcase (if (fx< b 16) (string-append "0" (number->string b 16)) (number->string b 16))))))
           (bytevector->u8-list bytes)))))

(define (%check-lines who start end)
  (unless (or (not start) (and (fixnum? start) (fx> start 0))) (assertion-violation who "not a line number or #f" start))
  (unless (or (not end) (and (fixnum? end) start (fx>= end start))) (assertion-violation who "not a line number after start, or #f" end)))

;; GitHub renders these files, and shows their lines only as plain text.
(define %rendered-extensions '(".md" ".markdown" ".org" ".rst" ".adoc"))

(define (%ends-with? s suffix)
  (let ([n (string-length s)] [m (string-length suffix)])
    (and (fx>= n m) (string-ci=? suffix (substring s (fx- n m) n)))))

(define (file-address remote revision path start end)
  (let ([f (%forge-of 'forges:file-address remote)])
    (unless (revision? revision) (assertion-violation 'forges:file-address "not a revision" revision))
    (unless (string? path) (assertion-violation 'forges:file-address "not a string" path))
    (%check-lines 'forges:file-address start end)
    (let* ([base (%base f remote)] [file (%encoded path)]
           [branch (%revision-branch revision)] [commit (%revision-commit revision)]
           [rev (%encoded (or branch commit))]
           [single? (or (not end) (fx= start end))]
           [n (lambda (x) (number->string x))])
      (case (%forge-kind f)
        [(github)
         (string-append base "/blob/" rev "/" file
                        (if start
                            (string-append (if (exists (lambda (e) (%ends-with? path e)) %rendered-extensions) "?plain=1" "")
                                           "#L" (n start) (if single? "" (string-append "-L" (n end))))
                            ""))]
        [(gitlab)
         (string-append base "/-/blob/" rev "/" file
                        (if start (string-append "#L" (n start) (if single? "" (string-append "-" (n end)))) ""))]
        [(forgejo gitea)
         (string-append base (if branch "/src/branch/" "/src/commit/") rev "/" file
                        (if start (string-append "#L" (n start) (if single? "" (string-append "-L" (n end)))) ""))]
        [(sourcehut)
         (string-append base "/tree/" rev "/item/" file
                        (if start (string-append "#L" (n start) (if single? "" (string-append "-" (n end)))) ""))]
        [else
         (string-append base "/src/" (%encoded commit) "/" file
                        (if start (string-append "#lines-" (n start) (if single? "" (string-append ":" (n end)))) ""))]))))

(define (commit-address remote commit)
  (let ([f (%forge-of 'forges:commit-address remote)])
    (unless (string? commit) (assertion-violation 'forges:commit-address "not a string" commit))
    (string-append (%base f remote)
                   (case (%forge-kind f)
                     [(gitlab) "/-/commit/"]
                     [(bitbucket) "/commits/"]
                     [else "/commit/"])
                   (%encoded commit))))

(define (repository-address remote)
  (%base (%forge-of 'forges:repository-address remote) remote))

(tables:set! forges 'github (forge (kind github) '("github.com") #f))
(tables:set! forges 'gitlab (forge (kind gitlab) '("gitlab.com") #f))
(tables:set! forges 'codeberg (forge (kind forgejo) '("codeberg.org") #f))
(tables:set! forges 'sourcehut (forge (kind sourcehut) '("git.sr.ht") #f))
(tables:set! forges 'bitbucket (forge (kind bitbucket) '("bitbucket.org") #f))

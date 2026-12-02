#!tuna
(import (forges) (git) (git-mode) (git-diff) (git-file) (diff) (diff-sections) (ui) (files) (browse-url) (web) (kill-ring)
        (buffers) (document) (views) (keys) (commands) (ask) (options))

(options:define-option remote #f (lambda (v) (or (not v) (string? v)))
  "The remote whose forge links go to; #f: the current branch's branch.B.remote, else git:current-remote.")

(options:define-option use-commit? #f boolean?
  "Whether file links name the commit rather than the branch.")

(define (%remote-name who repository)
  (or (remote)
      (let* ([branch (git:status-branch (git:status repository))]
             [configured (and branch (git:config repository (string-append "branch." branch ".remote")))])
        (and configured (not (string=? configured ".")) configured))
      (git:current-remote repository)
      (error who "No remote to link to")))

;; The configured URL, not git remote get-url's, so a local
;; url.insteadOf leaves the address as the forge knows it.
(define (%forge-remote who repository name)
  (let ([url (git:config repository (string-append "remote." name ".url"))])
    (unless url
      (error who (string-append "Remote " name " not found")))
    (or (forges:parse-remote url)
        (error who (string-append "Remote " name " contains an unsupported URL")))))

(define (%asked-remote who)
  (and (equal? (commands:prefix-argument) '(4))
       (let* ([repository (git-mode:current-repository)] [default (%remote-name who repository)])
         (ask:line-with-candidates (git-mode:question "Remote" default) (git:remotes repository) default))))

(define (%remote-for who repository asked)
  (%forge-remote who repository (or asked (%remote-name who repository))))

(define (%commit who repository revision)
  (or (git:resolve-commit repository revision)
      (error who (string-append revision " is not a commit"))))

(define (%use-commit?)
  (if (equal? (commands:prefix-argument) '(16)) (not (use-commit?)) (use-commit?)))

(define (%head-revision who repository)
  (forges:revision (%commit who repository "HEAD")
                   (and (not (%use-commit?)) (git:status-branch (git:status repository)))))

(define (%relative repository path)
  (let ([root (git:repository-root repository)])
    (and (fx> (string-length path) (string-length root)) (string=? root (substring path 0 (string-length root)))
         (substring path (string-length root) (string-length path)))))

;; A blob buffer shows a version of a file, so its address is that
;; version's; the index has none on the forge.
(define (%visited-file who b)
  (let ([blob-revision (buffers:with-buffer b (git-file:revision))])
    (if blob-revision
        (let ([repository (buffers:with-buffer b (git-mode:repository))])
          (values repository (buffers:with-buffer b (git-file:path))
                  (if (string=? blob-revision "{index}")
                      (%head-revision who repository)
                      (forges:revision (%commit who repository blob-revision) #f))))
        (let ([p (files:path b)])
          (unless p (error who "Not visiting a file"))
          (let* ([repository (or (git:find-repository (path-parent p)) (error who "Not inside a Git repository"))]
                 [file (or (%relative repository p) (error who "Not inside a Git repository"))])
            (values repository file (%head-revision who repository)))))))

;; As git-link: a region that ends at a line's start holds none of that
;; line.
(define (%lines view)
  (let* ([doc (buffers:document (views:buffer view))] [p (views:point view)] [m (views:mark view)])
    (if (and m (not (fx= m p)))
        (let* ([lo (fxmin m p)] [hi (fxmax m p)] [first (document:line doc lo)] [last (document:line doc hi)]
               [last (if (and (fx> last first) (fx= hi (document:line-start doc last))) (fx- last 1) last)])
          (values first (and (fx> last first) last)))
        (values (document:line doc p) #f))))

(define (%file-address who)
  (let* ([asked (%asked-remote who)] [view (views:current)] [b (and view (views:buffer view))])
    (unless b (error who "Not visiting a file"))
    (let-values ([(repository path revision) (%visited-file who b)])
      (let-values ([(start end) (if (eq? (commands:prefix-argument) '-) (values #f #f) (%lines view))])
        (forges:file-address (%remote-for who repository asked) revision path start end)))))

(define (%copy! address)
  (kill-ring:push! (list address))
  (ask:message address))

(define (%browse! address) (browse-url:open address (web:current-client)))

(commands:define-command (copy-file)
  "Copies the address of the visited file on its forge, at point's line or the region's lines, and says it; with C-u asks the remote, with C-u C-u inverts git-links:use-commit?, with a negative argument names no lines."
  (%copy! (%file-address 'git-links:copy-file)))

(commands:define-command (browse-file)
  "Opens the address of the visited file on its forge, at point's line or the region's lines; with C-u asks the remote, with C-u C-u inverts git-links:use-commit?, with a negative argument names no lines."
  (%browse! (%file-address 'git-links:browse-file)))

(define (%headers-revision view)
  (let ([b (views:buffer view)])
    (and (git-diff:buffer-revision b)
         (let up ([s (ui:section-at view)])
           (and s (if (eq? (ui:section-type s) 'headers) (git-diff:buffer-revision b) (up (ui:section-parent s b))))))))

(define (%commit-at-point)
  (let ([view (views:current)])
    (or (git-mode:value-at-point '(commit))
        (and view (views:buffer view) (%headers-revision view)))))

(define (%commit-address who repository asked commit)
  (forges:commit-address (%remote-for who repository asked) (%commit who repository commit)))

(commands:define-command (copy-commit [commit (or (%commit-at-point) (git-mode:read-branch-or-commit "Copy address of commit"))])
  "Copies the address of COMMIT's page on the forge, by default the commit at point, and says it; with C-u asks the remote."
  (let ([repository (git-mode:current-repository)])
    (%copy! (%commit-address 'git-links:copy-commit repository (%asked-remote 'git-links:copy-commit) commit))))

(commands:define-command (browse-commit [commit (or (%commit-at-point) (git-mode:read-branch-or-commit "Browse commit"))])
  "Opens COMMIT's page on the forge, by default the commit at point; with C-u asks the remote."
  (let ([repository (git-mode:current-repository)])
    (%browse! (%commit-address 'git-links:browse-commit repository (%asked-remote 'git-links:browse-commit) commit))))

(define (%repository-address who)
  (let* ([asked (%asked-remote who)] [repository (git-mode:current-repository)])
    (forges:repository-address (%remote-for who repository asked))))

(commands:define-command (copy-repository)
  "Copies the address of the repository's page on its forge, and says it; with C-u asks the remote."
  (%copy! (%repository-address 'git-links:copy-repository)))

(commands:define-command (browse-repository)
  "Opens the repository's page on its forge; with C-u asks the remote."
  (%browse! (%repository-address 'git-links:browse-repository)))

(define (%commit-at-point-address who)
  (let ([commit (%commit-at-point)])
    (and commit (%commit-address who (git-mode:current-repository) #f commit))))

(commands:define-command (browse-commit-at-point)
  "C-c C-o on a commit, or in a commit buffer's headers: opens the commit's page on the forge; elsewhere as git-mode:browse-thing."
  (let ([address (%commit-at-point-address 'git-links:browse-commit-at-point)])
    (if address (%browse! address) (git-mode:browse-thing))))

(commands:define-command (copy-commit-at-point)
  "C-c C-w on a commit, or in a commit buffer's headers: copies the address of the commit's page and says it; elsewhere as git-mode:copy-thing."
  (let ([address (%commit-at-point-address 'git-links:copy-commit-at-point)])
    (if address (%copy! address) (git-mode:copy-thing))))

;; A committed change's file is shown at its commit; a file with changes
;; not yet committed has no such version, so it is linked as the visited
;; file is, at the branch.
(define (%file-at-point-address who)
  (let* ([view (views:current)] [b (views:buffer view)] [repository (git-mode:current-repository)]
         [section (ui:section-at view)] [file-section (and section (diff-sections:file-section-of section b))])
    (and file-section
         (let* ([path (ui:section-value file-section)]
                [revision (and (eq? (git-mode:section-side file-section view) 'committed)
                               (document:node-attribute file-section 'revision #f))]
                [line (and (eq? (ui:section-type section) 'hunk) (diff:hunk-new-start (diff-sections:hunk section)))])
           (forges:file-address (%remote-for who repository #f)
                                (if revision (forges:revision (%commit who repository revision) #f) (%head-revision who repository))
                                path line #f)))))

(commands:define-command (browse-file-at-point)
  "C-c C-o on a file or hunk row: opens the file on the forge, at the row's commit, or the branch for changes not committed, at the hunk's first new line; elsewhere as git-mode:browse-thing."
  (let ([address (%file-at-point-address 'git-links:browse-file-at-point)])
    (if address (%browse! address) (git-mode:browse-thing))))

(commands:define-command (copy-file-at-point)
  "C-c C-w on a file or hunk row: copies the address git-links:browse-file-at-point opens, and says it; elsewhere as git-mode:copy-thing."
  (let ([address (%file-at-point-address 'git-links:copy-file-at-point)])
    (if address (%copy! address) (git-mode:copy-thing))))

(keys:remap! git-mode:commit-section-keys git-mode:browse-thing browse-commit-at-point)
(keys:remap! git-mode:commit-section-keys git-mode:copy-thing copy-commit-at-point)
(keys:remap! git-diff:revision-keymap git-mode:browse-thing browse-commit-at-point)
(keys:remap! git-diff:revision-keymap git-mode:copy-thing copy-commit-at-point)
(keys:remap! git-mode:file-section-keys git-mode:browse-thing browse-file-at-point)
(keys:remap! git-mode:file-section-keys git-mode:copy-thing copy-file-at-point)

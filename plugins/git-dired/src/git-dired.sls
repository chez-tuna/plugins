#!tuna
(import (git) (git-mode) (git-log) (git-status) (git-file) (dired) (transient) (buffers) (document) (views) (keys) (commands)
        (modes) (hooks) (options) (tables) (web))

(define %self (current-owner))

(modes:define-minor-mode mode
  "Whether a folder listing inside a repository colours its entries by their state in git and letters them, as VS Code's explorer does."
  (default #t)
  (on-change (lambda (on?) (for-each %mark-soon! (filter dired:folder (buffers:all))))))

;; As VS Code's explorer: a state's letter, and the states a folder takes
;; from what it holds, the most urgent first; an ignored file colours no
;; folder.
(define %urgency '(conflict modified added renamed type-changed untracked ignored))

(define (%letter state)
  (case state
    [(conflict) "!"] [(modified) "M"] [(added) "A"] [(renamed) "R"] [(type-changed) "T"] [(untracked) "U"] [(ignored) "I"]
    [else ""]))

(define (%face state)
  (case state
    [(conflict) 'git-dired.conflict] [(modified) 'git-dired.modified] [(added) 'git-dired.added] [(renamed) 'git-dired.renamed]
    [(type-changed) 'git-dired.type-changed] [(untracked) 'git-dired.untracked] [else 'git-dired.ignored]))

(define (%more-urgent a b)
  (cond [(not a) b] [(not b) a] [(< (length (memq a %urgency)) (length (memq b %urgency))) b] [else a]))

(define (%starts? s prefix) (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (%state-of relative folder? states)
  (fold-left
    (lambda (found entry)
      (let ([path (car entry)] [state (cdr entry)])
        (cond
          [(string=? path relative) (%more-urgent found state)]
          [(and folder? (string=? path (string-append relative "/"))) (%more-urgent found state)]
          [(and folder? (%starts? path (string-append relative "/")) (not (eq? state 'ignored))) (%more-urgent found state)]
          [(and (fx> (string-length path) 0) (char=? (string-ref path (fx- (string-length path) 1)) #\/) (%starts? relative path)
                (memq state '(untracked ignored)))
           (%more-urgent found state)]
          [else found])))
    #f states))

(buffers:define-layer %marks)

(define (%spans b repository states)
  (let ([root (git:repository-root repository)])
    (fold-right
      (lambda (entry acc)
        (let* ([path (dired:entry-path entry)] [relative (if (%starts? path root) (substring path (string-length root) (string-length path)) path)]
               [state (%state-of relative (file-directory? path) states)])
          (if state
              (cons (list (fx+ (document:node-start entry) 1) (fx- (document:node-end entry) 1)
                          (list (cons 'face (%face state)) (cons 'git-dired-letter (%letter state))))
                    acc)
              acc)))
      '() (dired:entries b))))

(define (%clear! b)
  (buffers:set-spans! (buffers:layer b %marks) 0 (document:length (buffers:document b)) '()))

(define %marking (make-weak-eq-hashtable))

;; Marks follow each read of the folder; one read while git answers for
;; another marks once more when that ends.
(define (%mark-soon! b)
  (if (eq-hashtable-contains? %marking b)
      (eq-hashtable-set! %marking b #t)
      (begin
        (eq-hashtable-set! %marking b #f)
        (call-as-owner %self
          (lambda ()
            (spawn-task
              (lambda (restore)
                (let loop ()
                  (guard (c [(not (cancelled? c)) (report c)])
                    (%mark! b))
                  (if (and (buffers:live? b) (eq-hashtable-ref %marking b #f))
                      (begin (eq-hashtable-set! %marking b #f) (loop))
                      (eq-hashtable-delete! %marking b))))))))))

(define (%mark! b)
  (let* ([folder (and (buffers:live? b) (dired:folder b))] [repository (and folder (git:find-repository folder))])
    (cond
      [(not folder) (void)]
      [(not (and repository (buffers:with-buffer b (mode)))) (%clear! b)]
      [else
       (let* ([root (git:repository-root repository)]
              [relative (if (%starts? folder root) (substring folder (string-length root) (string-length folder)) "")]
              [states (git:file-states-under repository relative)])
         (when (buffers:live? b)
           (buffers:set-spans! (buffers:layer b %marks) 0 (document:length (buffers:document b)) (%spans b repository states))))])))

(define (%after-read b) (%mark-soon! b))

(define (%command-ended repository command)
  (let ([root (git:repository-root repository)])
    (for-each (lambda (b) (when (%starts? (dired:folder b) root) (%mark-soon! b)))
              (filter dired:folder (buffers:all)))))

(define (%listing-paths who)
  (let ([v (views:current)])
    (values (git-mode:current-repository) (dired:operation-paths v #f))))

(define (%relative repository path)
  (let ([root (git:repository-root repository)])
    (if (%starts? path root) (substring path (string-length root) (string-length path)) path)))

(commands:define-command (stage)
  "Stages the marked files, or the file at point, as Magit's magit-dired-stage."
  (let-values ([(repository paths) (%listing-paths 'git-dired:stage)])
    (git-mode:run repository (append '("add" "--") (map (lambda (p) (%relative repository p)) paths)))))

(commands:define-command (unstage)
  "Unstages the marked files, or the file at point, as Magit's magit-dired-unstage."
  (let-values ([(repository paths) (%listing-paths 'git-dired:unstage)])
    (git:unstage repository (map (lambda (p) (%relative repository p)) paths))))

(commands:define-command (log [follow (commands:prefix-argument)])
  "Shows the log of the marked files, or of the listing's folder, as Magit's magit-dired-log; with C-u and one file, following renames."
  (let* ([b (buffers:current)] [repository (git-mode:current-repository)]
         [marked (filter (lambda (e) (eqv? (dired:entry-mark e) #\*)) (dired:entries b))]
         [files (if (pair? marked) (map dired:entry-path marked) (list (dired:folder b)))]
         [arguments (remove "--graph" (git-log:arguments))]
         [arguments (if (and follow (not (member "--follow" arguments)) (null? (cdr files))) (cons "--follow" arguments) arguments)])
    (git-log:show-locked repository (list (or (git:status-branch (git:status repository)) "HEAD")) arguments
                         (map (lambda (p) (%relative repository p)) files))))

(transient:define-menu menu "Git on the marked files of a folder listing." (title "File"))

(commands:define-command (dispatch)
  "Shows git-dired:menu."
  (git-mode:current-repository)
  (transient:show! menu))

(transient:add! menu "File actions"
  (transient:command "s" "Stage" stage)
  (transient:command "u" "Unstage" unstage))
(transient:add! menu "Inspect"
  (transient:command "l" "Log" log))
(transient:add! menu "Navigate"
  (transient:command "g" "Goto status" git-status:show-here)
  (transient:command "G" "Goto magit" git-file:display-repository-buffer))

(keys:bind! dired:keymap "C-c M-g" dispatch)
(hooks:add! dired:after-read %after-read)
(hooks:add! git:command-ended %command-ended)
;; The letter is drawn after the name by the stylesheet, since the name's
;; text ends the entry and leaves no place after it to draw into.
(tables:set! views:span-properties 'git-dired-letter (lambda (letter) (list (cons "data-git-dired-letter" letter))))
(tables:set! web:stylesheets 'git-dired "git-dired/git-dired.css")

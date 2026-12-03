#!tuna
(import (git) (git-mode) (git-status) (git-log) (runs) (transient) (ask) (ui) (keys) (commands) (web) (hooks) (options)
        (tables))

(options:define-option graph? #t boolean? "Whether Bisect Rest draws the commit graph.")

(define (%git-file repository name) (string-append (git:repository-git-folder repository) name))

(define (%bisecting? repository) (file-exists? (%git-file repository "BISECT_LOG")))

(define (%file-lines path)
  (if (file-exists? path)
      (let loop ([chars (string->list (call-with-input-file path get-string-all))] [line '()] [acc '()])
        (cond
          [(null? chars) (reverse (if (null? line) acc (cons (list->string (reverse line)) acc)))]
          [(char=? (car chars) #\newline) (loop (cdr chars) '() (if (null? line) acc (cons (list->string (reverse line)) acc)))]
          [else (loop (cdr chars) (cons (car chars) line) acc)]))
      '()))

;; BISECT_TERMS holds the new term, then the old one.
(define (%terms repository) (%file-lines (%git-file repository "BISECT_TERMS")))

;; The menu is shown for a repository, its scope, so drawing it runs no git.
(define (%in-progress?)
  (let ([repository (or (transient:scope) (git-mode:find-current-repository))]) (and repository (%bisecting? repository))))

(transient:define-menu menu "Finding the commit that brought a change, with git bisect." (title "Bisect"))

;; Each command git-bisect starts says Bisecting...done after git-mode has
;; said how it ended, as Magit's sentinel does.
(define %bisect-commands (make-weak-eq-hashtable))

(define (%bisect-ended repository command)
  (when (eq-hashtable-ref %bisect-commands command #f)
    (eq-hashtable-delete! %bisect-commands command)
    (ask:message "Bisecting...done")))

(define (%write-output! repository output)
  (call-with-output-file (%git-file repository "BISECT_CMD_OUTPUT") (lambda (p) (put-string p output)) 'replace))

(define (%bisect! subcommand arguments)
  (let ([repository (git-mode:current-repository)])
    (ask:message "Bisecting...")
    (let ([command (git-mode:start repository (cons* "bisect" subcommand arguments)
                                   (lambda (command)
                                     (when (eqv? (git:command-exit command) 0)
                                       (%write-output! repository (git:command-output command)))))])
      (eq-hashtable-set! %bisect-commands command #t))
    (void)))

(define (%assert-bisecting! who)
  (unless (%bisecting? (git-mode:current-repository))
    (error who "Not bisecting")))

(define (%read-start-arguments arguments)
  (let* ([bad (git-mode:read-branch-or-commit
                (string-append "Start bisect with " (or (transient:argument-value arguments "--term-new=") "bad") " revision"))]
         [good (git-mode:read-other-branch-or-commit
                 (string-append (or (transient:argument-value arguments "--term-old=") "Good") " revision") bad)])
    (values bad good arguments)))

(define (%read-start)
  (when (%in-progress?)
    (error 'git-bisect:start "Already bisecting"))
  (%read-start-arguments (transient:arguments menu)))

(define (%check-start! who repository bad good arguments)
  (unless (guard (c [(git:failed-condition? c) #f]) (git:merged? repository good bad))
    (error who (string-append "The " (or (transient:argument-value arguments "--term-old=") "good") " revision (" good
                              ") has to be an ancestor of the " (or (transient:argument-value arguments "--term-new=") "bad")
                              " one (" bad ")")))
  (unless (null? (git:status-entries (git:status repository)))
    (error who "Cannot bisect with uncommitted changes")))

(commands:define-command (start [(bad good arguments) (%read-start)])
  "Starts bisecting with BAD and GOOD, the commits where the change is and is not."
  (let ([repository (git-mode:current-repository)])
    (when (%bisecting? repository)
      (error 'git-bisect:start "Already bisecting"))
    (%check-start! 'git-bisect:start repository bad good arguments)
    (%bisect! "start" (append arguments (list bad good)))))

(define (%term who index)
  (let ([terms (%terms (git-mode:current-repository))])
    (unless (fx> (length terms) index)
      (error who "Not bisecting"))
    (list-ref terms index)))

(commands:define-command (bad)
  "Marks HEAD with the new term, bad unless the bisect started with another."
  (%bisect! (%term 'git-bisect:bad 0) '()))

(commands:define-command (good)
  "Marks HEAD with the old term, good unless the bisect started with another."
  (%bisect! (%term 'git-bisect:good 1) '()))

(commands:define-command (mark)
  "Asks whether HEAD has the new term or the old one, and marks it so."
  (let ([new (%term 'git-bisect:mark 0)] [old (%term 'git-bisect:mark 1)])
    (%bisect! (ask:multiple-choice "Mark HEAD as " (list (ask:option "n" (string-append "new (" new ")") new)
                                                        (ask:option "o" (string-append "old (" old ")") old)))
              '())))

(commands:define-command (skip)
  "Skips HEAD, so git chooses another commit to test."
  (%assert-bisecting! 'git-bisect:skip)
  (%bisect! "skip" '()))

(commands:define-command (reset)
  "Ends bisecting, going back to the commit before it started."
  (git-mode:confirm (git-mode:confirmation reset-bisect) "Reset bisect? ")
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (git-mode:run repository '("bisect" "reset"))
        (let ([output (%git-file repository "BISECT_CMD_OUTPUT")])
          (when (file-exists? output)
            (delete-file output)))))))

(define (%read-run)
  (let-values ([(bad good arguments) (if (%in-progress?) (values #f #f '()) (%read-start-arguments (transient:arguments menu)))])
    (values (ask:line "Bisect shell command: ") bad good arguments)))

;; A run of a bisect not yet started starts it and waits, as git bisect
;; run needs one under way.
(commands:define-command (run [(line bad good arguments) (%read-run)])
  "Runs LINE in the user's shell at each step until git finds the first bad commit; given BAD and GOOD, starts bisecting first."
  (let ([repository (git-mode:current-repository)])
    (git-mode:call-with-failures-reported repository
      (lambda ()
        (when (and bad good)
          (%check-start! 'git-bisect:run repository bad good arguments)
          (%write-output! repository (utf8->string (git-mode:run repository (append '("bisect" "start") (list bad good) arguments)))))
        (%assert-bisecting! 'git-bisect:run)
        (%bisect! "run" (append (runs:shell) (list line)))))))

(commands:define-command (show-menu)
  "Shows the bisect menu."
  (transient:show! menu (git-mode:current-repository)))

;;; The status buffer's sections

;; git quotes the term from 2.55 on.
(define (%first-bad line)
  (let ([n (string-length line)])
    (exists
      (lambda (suffix)
        (and (fx> n (string-length suffix))
             (string=? suffix (substring line (fx- n (string-length suffix)) n))
             (let ([hash (substring line 0 (fx- n (string-length suffix)))])
               (and (fx>= (string-length hash) 40)
                    (for-all (lambda (c) (or (char-numeric? c) (char<=? #\a c #\z))) (string->list hash))
                    hash))))
      '(" is the first bad commit" " is the first 'bad' commit"))))

;; git may print the line naming the first bad commit after others, so
;; every line is looked at, as Magit's magit-insert-bisect-output does.
(define (output-section repository status)
  (if (%bisecting? repository)
      (let* ([lines (let ([saved (%file-lines (%git-file repository "BISECT_CMD_OUTPUT"))])
                      (if (pair? saved)
                          saved
                          '("Bisecting: (no saved bisect output)"
                            "It appears you have invoked \"git bisect\" from a shell."
                            "There is nothing wrong with that, we just cannot display"
                            "anything useful here.  Consult the shell output instead.")))]
             [bad-line (if (%first-bad (car lines)) (car lines) (find %first-bad lines))]
             [body (if (and bad-line (eq? bad-line (car lines))) (cdr lines) lines)])
        (list (if bad-line
                  (apply git-mode:commit-section `((type . commit) (value . ,(%first-bad bad-line))) bad-line (append body '("")))
                  (apply ui:section '((type . bisect-output) (value . #f)) (car body) (append (cdr body) '(""))))))
      '()))

;; git writes BISECT_NAMES as its sq_quote does: each word in single
;; quotes, a ' or ! as '\'' or '\!', the paths after a '--'.
(define (%bisect-paths repository)
  (let ([line (let ([ls (%file-lines (%git-file repository "BISECT_NAMES"))]) (if (pair? ls) (car ls) ""))])
    (let loop ([cs (string->list line)] [quoted? #f] [word #f] [words '()])
      (define (ended) (if word (cons (list->string (reverse word)) words) words))
      (cond
        [(null? cs)
         (let ([words (reverse (ended))])
           (if (and (pair? words) (string=? (car words) "--")) (cdr words) words))]
        [quoted? (if (char=? (car cs) #\') (loop (cdr cs) #f word words) (loop (cdr cs) #t (cons (car cs) word) words))]
        [(char=? (car cs) #\') (loop (cdr cs) #t (or word '()) words)]
        [(and (char=? (car cs) #\\) (pair? (cdr cs))) (loop (cddr cs) #f (cons (cadr cs) (or word '())) words)]
        [(char=? (car cs) #\space) (loop (cdr cs) #f #f (ended))]
        [else (loop (cdr cs) #f (cons (car cs) (or word '())) words)]))))

(define (rest-section repository status)
  (if (%bisecting? repository)
      (let ([rows (git-log:commit-rows repository '("--bisect")
                                       (append '("--decorate") (if (graph?) '("--graph") '())
                                               (if (file-exists? (%git-file repository "BISECT_FIRST_PARENT")) '("--first-parent") '()))
                                       (%bisect-paths repository))])
        (list (apply ui:section '((type . bisect-view) (value . #f)) (format "Bisect Rest (~a)" (length rows)) (append rows '("")))))
      '()))

(define (%term-face term)
  (cond
    [(string=? term "bad") "git-bisect.bad"]
    [(string=? term "good") "git-bisect.good"]
    [(string=? term "skip") "git-bisect.skip"]
    [else "git-mode.ref-other"]))

(define (%short-names repository names)
  (if (null? names)
      '()
      (map (lambda (line) (let ([space (let find ([i 0]) (if (char=? (string-ref line i) #\space) i (find (fx+ i 1))))])
                            (cons (substring line 0 space) (substring line (fx+ space 1) (string-length line)))))
           (git:output-lines (git:query repository (cons* "log" "--no-walk=unsorted" "--format=%H %h" names))))))

(define (log-section repository status)
  (if (%bisecting? repository)
      (let* ([log (git:bisect-log repository)]
             [commits (apply append (map git:bisect-step-commits (git:bisect-log-steps log)))]
             [shorts (%short-names repository (map git:bisect-commit-name commits))]
             [items (append
                      (map (lambda (step)
                             (apply ui:section `((type . bisect-item) (value . ,(git:bisect-step-line step)) (hidden . #t))
                                    (git:bisect-step-line step)
                                    (append
                                      (map (lambda (c)
                                             (git-mode:commit-section `((type . commit) (value . ,(git:bisect-commit-name c)))
                                               (list (git-mode:face-span "git-status.hash" (let ([short (assoc (git:bisect-commit-name c) shorts)]) (if short (cdr short) (git:bisect-commit-name c)))) " "
                                                     (git-mode:face-span (%term-face (git:bisect-commit-term c)) (git:bisect-commit-term c)) " "
                                                     (git:bisect-commit-subject c))))
                                           (git:bisect-step-commits step))
                                      '(""))))
                           (git:bisect-log-steps log))
                      (let ([first-bad (git:bisect-log-first-bad log)])
                        (if first-bad
                            (list (ui:section '((type . bisect-item) (value . #f)) (string-append first-bad " is the first bad commit")))
                            '())))])
        (list (apply ui:section '((type . bisect-log) (value . #f)) (format "Bisect Log (~a)" (length items)) (append items '("")))))
      '()))

(transient:add! menu "Arguments"
  (transient:shown-if (lambda () (not (%in-progress?))) (transient:switch "- n" "Don't checkout commits" "--no-checkout"))
  (transient:shown-if (lambda () (not (%in-progress?))) (transient:switch "- p" "Follow only first parent of a merge" "--first-parent"))
  (transient:at-level 6 (transient:shown-if (lambda () (not (%in-progress?)))
                          (transient:valued-switch "= o" "Old/good term" "--term-old=" (lambda (q) (ask:line q)))))
  (transient:at-level 6 (transient:shown-if (lambda () (not (%in-progress?)))
                          (transient:valued-switch "= n" "New/bad term" "--term-new=" (lambda (q) (ask:line q))))))
(transient:add-computed! menu "Actions"
  (lambda ()
    (if (%in-progress?)
        (list (transient:command "B" "Bad" bad)
              (transient:command "g" "Good" good)
              (transient:at-level 6 (transient:command "m" "Mark" mark))
              (transient:command "k" "Skip" skip)
              (transient:command "r" "Reset" reset)
              (transient:command "s" "Run script" run))
        (list (transient:command "B" "Start" start)
              (transient:command "s" "Start script" run)))))
(transient:add! git-mode:dispatch-menu #f (transient:command "B" "Bisect" show-menu))
(keys:bind! git-mode:keymap "B" show-menu)
(hooks:add! git-status:sections output-section -6)
(hooks:add! git-status:sections rest-section -5)
(hooks:add! git-status:sections log-section -4)
(hooks:add! git:command-ended %bisect-ended 10)
(tables:set! web:stylesheets 'git-bisect "git-bisect/git-bisect.css")

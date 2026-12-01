#!tuna
(import (projects) (shell-commands) (command-picker) (buffer-picker) (file-picker) (status-line) (replace) (search) (completion) (files)
        (buffers) (views) (layout) (web) (commands) (keys) (options) (tables) (saved))

(tables:define-table keymap "The project commands, bound to C-x p.")

(options:define-option compile-buffer-name #f (lambda (v) (or (not v) (procedure? v)))
  "#f, or a procedure of a project that returns the name of the buffer project-commands:compile builds it in; #f leaves shell-commands:compile-buffer-name's.")

(options:define-option preview-delay 0 (lambda (v) (and (real? v) (>= v 0)))
  "How long, in seconds, a file of project-commands:find-file must stay selected before it is previewed.")

(saved:define-saved file-history '() (lambda (v) (and (list? v) (for-all string? v))))

(define %self (current-owner))

(define (%current-project) (projects:find-or-ask (files:directory)))

(define (%check-project who project)
  (unless (projects:project? project)
    (assertion-violation who "not a project" project)))

(define (%check-display-view who display-view)
  (unless (or (not display-view) (procedure? display-view))
    (assertion-violation who "neither a procedure nor #f" display-view)))

(define (%check-source-arguments who project display-view)
  (%check-project who project)
  (%check-display-view who display-view))

(define (%listing project first candidates)
  (lambda (emit)
    (let ([stop #f])
      (lambda (prefix)
        (cond
          [(eof-object? prefix) (when stop (stop))]
          [(not stop)
           (unless (fx= (vector-length first) 0) (emit first))
           (set! stop
             (call-as-owner %self
               (lambda ()
                 (projects:list-files project
                   (lambda (paths)
                     (if (eof-object? paths)
                         (emit 'done)
                         (let ([found (candidates paths)])
                           (unless (fx= (vector-length found) 0) (emit found)))))))))])))))

(define (%under root paths) (vector-map (lambda (path) (cons path (string-append root path))) paths))

(define (files project display-view)
  (%check-source-arguments 'project-commands:files project display-view)
  (let ([root (projects:root project)])
    (let-values ([(show end) (if display-view (completion:file-preview display-view) (values #f #f))])
      (completion:source
        (stream (%listing project '#() (lambda (paths) (%under root paths))))
        (title "Project files")
        (narrow #\f)
        (category completion:relative-file-category)
        (preview show end)
        (preview-delay (preview-delay))))))

(define (buffers project display-view)
  (%check-source-arguments 'project-commands:buffers project display-view)
  (buffer-picker:buffers display-view (projects:buffers project)))

;; C-x b makes its sources before its read starts, so asking for a
;; project there would put a question before the one the user asked for.
(define (%current-project-without-asking) (projects:find (files:directory)))

(define (current-project-buffers display-view)
  (%check-display-view 'project-commands:current-project-buffers display-view)
  (let ([project (%current-project-without-asking)])
    (completion:hidden-source (buffer-picker:buffers display-view (if project (projects:buffers project) '()))
                              #\p "Project")))

(define (current-project-recent-files display-view)
  (%check-display-view 'project-commands:current-project-recent-files display-view)
  (let ([project (%current-project-without-asking)])
    (completion:hidden-source
      (if project
          (file-picker:recent-files display-view
            (filter (lambda (path) (projects:holds-folder? project (path-parent path))) (files:recent-files))
            (projects:root project))
          (file-picker:recent-files display-view '()))
      #\p "Project")))

(define (%sources? v) (and (list? v) (for-all procedure? v)))

(options:define-option file-sources (list files) %sources?
  "Procedures called by project-commands:find-file with the project and the procedure layout:call-with-display-view gives, each returning a source whose values are paths or buffers.")

(options:define-option buffer-sources (list buffers) %sources?
  "Procedures called by project-commands:switch-to-buffer with the project and the procedure layout:call-with-display-view gives, each returning a source of buffers.")

(define (%read-project-file project)
  (layout:call-with-display-view
    (lambda (display-view)
      (completion:read (format "Find file in ~a: " (files:abbreviated-path (projects:root project)))
        (map (lambda (source) (source project display-view)) (file-sources))
        file-history))))

(define (%read-project-buffer project)
  (layout:call-with-display-view
    (lambda (display-view)
      (completion:read "Switch to buffer: "
        (map (lambda (source) (source project display-view)) (buffer-sources))
        buffer-picker:buffer-history))))

(define (%read-project-folder project)
  (let ([root (projects:root project)] [folders (projects:make-folder-collector)])
    (completion:read (format "Find folder in ~a: " (files:abbreviated-path root))
      (list (completion:source
              (stream (%listing project (vector (cons "./" root)) (lambda (paths) (%under root (folders paths)))))
              (category completion:relative-file-category)))
      file-history)))

(define (%in-root who project thunk)
  (%check-project who project)
  (options:with ([files:directory-override (cons (buffers:current) (projects:root project))])
    (thunk)))

(commands:define-command (find-file [chosen (%read-project-file (%current-project))])
  "Shows CHOSEN in the selected view: a buffer, or a path, whose file it visits."
  (layout:switch-to-buffer (if (buffers:buffer? chosen) chosen (files:visit chosen))))

(commands:define-command (switch-to-buffer [buffer (%read-project-buffer (%current-project))])
  "Shows BUFFER, read from the current project's buffers, in the selected view."
  (layout:switch-to-buffer buffer))

(commands:define-command (find-folder [folder (%read-project-folder (%current-project))])
  "Visits FOLDER, read from the folders of the current project's files, in the selected view."
  (layout:switch-to-buffer (files:visit folder)))

(commands:define-command (visit-root [project (%current-project)])
  "Visits PROJECT's root folder in the selected view."
  (%check-project 'project-commands:visit-root project)
  (layout:switch-to-buffer (files:visit (projects:root project))))

(commands:define-command (compile [project (%current-project)])
  "Runs shell-commands:compile in PROJECT's root, in the buffer project-commands:compile-buffer-name names for it when set."
  (%in-root 'project-commands:compile project
    (lambda ()
      (let ([name (compile-buffer-name)])
        (if name
            (options:with ([shell-commands:compile-buffer-name (lambda () (name project))])
              (commands:run shell-commands:compile))
            (commands:run shell-commands:compile))))))

(commands:define-command (shell-command [project (%current-project)])
  "Runs shell-commands:shell-command in PROJECT's root."
  (%in-root 'project-commands:shell-command project (lambda () (commands:run shell-commands:shell-command))))

(commands:define-command (async-shell-command [project (%current-project)])
  "Runs shell-commands:async-shell-command in PROJECT's root."
  (%in-root 'project-commands:async-shell-command project (lambda () (commands:run shell-commands:async-shell-command))))

(commands:define-command (execute-extended-command [project (%current-project)])
  "Reads a command with M-x and runs it with PROJECT's root as the current buffer's folder."
  (%in-root 'project-commands:execute-extended-command project (lambda () (commands:run command-picker:execute-extended-command))))

(define (%check-text who text)
  (unless (string? text) (assertion-violation who "not a string" text)))

;; The listing gives paths in no promised order, so they are gathered and
;; sorted, as git lists Emacs's project-files. A stop passes every
;; handler, so a winder stops the listing; it also runs at each pause of
;; the task, which stops nothing.
(define (%project-paths project)
  (let ([root (projects:root project)] [found '()] [stop #f] [done? #f] [task (current-task)])
    (dynamic-wind
      void
      (lambda ()
        (suspend
          (lambda (resume)
            (set! stop
              (call-as-owner %self
                (lambda ()
                  (projects:list-files project
                    (lambda (paths)
                      (if (eof-object? paths)
                          (begin
                            (set! done? #t)
                            (resume (lambda () (map (lambda (path) (string-append root path)) (list-sort string<? found)))))
                          (vector-for-each (lambda (path) (set! found (cons path found))) paths))))))))))
      (lambda ()
        (when (and stop (not done?) (not (memq (task-state task) '(paused woken))))
          (stop))))))

(commands:define-command (query-replace-regexp [(from to) (replace:read-pair "Query replace (regexp)" search:regexp)]
                                               [project (%current-project)])
  "Asks about each match of the regexp FROM in each of PROJECT's files that holds one, in the order of their paths, replacing it with TO, as replace:query-replace-in-files! asks."
  (%check-text 'project-commands:query-replace-regexp from)
  (%check-text 'project-commands:query-replace-regexp to)
  (%check-project 'project-commands:query-replace-regexp project)
  (replace:query-replace-in-files! (web:current-client) (replace:make-query from search:regexp) to (%project-paths project)))

(define (show-project-path view)
  (unless (views:view? view)
    (assertion-violation 'project-commands:show-project-path "not a view" view))
  (let* ([b (views:buffer view)] [project (and b (projects:find (files:directory b)))])
    (and project
         (let ([root (projects:root project)] [path (files:path b)])
           (if (and path (fx> (string-length path) (string-length root))
                    (string=? root (substring path 0 (string-length root))))
               (string-append (projects:name project) "/" (substring path (string-length root) (string-length path)))
               (projects:name project))))))

(status-line:define-segment project-path (show show-project-path))

(keys:bind! keys:global "C-x p" keymap)
(keys:bind! keymap "f" find-file)
(keys:bind! keymap "b" switch-to-buffer)
(keys:bind! keymap "c" compile)
(keys:bind! keymap "!" shell-command)
(keys:bind! keymap "&" async-shell-command)
(keys:bind! keymap "x" execute-extended-command)
(keys:bind! keymap "d" find-folder)
(keys:bind! keymap "D" visit-root)
(keys:bind! keymap "r" query-replace-regexp)

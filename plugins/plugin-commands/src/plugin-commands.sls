#!tuna
(import (plugins) (commands) (ask) (ending) (buffers) (document) (modes) (layout) (options) (tables) (hooks))

(tables:define-table keymap "Keys in the list of plugins.")

(hooks:define-hook mode-hook "Called in each buffer that turns on plugin-commands:mode.")

(modes:define-major-mode mode (parent modes:special) (lighter "Plugins") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define (%short commit) (if commit (substring commit 0 (min 8 (string-length commit))) "-"))

(define (%names names) (format "~{~a~^, ~}" names))

(define (%read-available)
  (let ([running (plugins:installed)])
    (ask:choice "Install plugin: "
      (map (lambda (entry) (vector (symbol->string (car entry)) (car entry) (format "source ~a" (cdr entry))))
           (remp (lambda (entry) (memq (car entry) running)) (plugins:available))))))

(define (%read-running question keep?)
  (ask:choice question
    (map (lambda (entry)
           (vector (symbol->string (plugins:entry-name entry)) (plugins:entry-name entry)
                   (format "~a ~a" (plugins:entry-source entry) (%short (plugins:entry-commit entry)))))
         (filter keep? (plugins:entries)))))

(define (%from-git? entry) (and (plugins:entry-commit entry) #t))

(define (%read-source)
  (ask:choice "Update source: " (map (lambda (name) (cons (symbol->string name) name)) (plugins:sources))))

(define (%read-commit name)
  (ask:choice (format "Go back with ~a to: " name)
    (map (lambda (entry) (vector (%short (car entry)) (car entry) (cdr entry)))
         (plugins:history name))))

(define (%apply! plan)
  (let ([changes (plugins:plan-changes plan)]
        [left (append (map (lambda (name) (format "~a is pinned" name)) (plugins:plan-pinned plan))
                      (map (lambda (name) (format "~a needs a newer Tuna: run install.sh" name)) (plugins:plan-held plan)))])
    (if (null? changes)
        (ask:message (format "Nothing to change~{; ~a~}" left))
        (when (or (null? (plugins:plan-switches plan))
                  (ask:y-or-n?
                    (format "~{~a~^; ~}; continue? "
                      (map (lambda (s) (format "~a would come from ~a, not ~a" (plugins:switch-name s) (plugins:switch-to s) (plugins:switch-from s)))
                           (plugins:plan-switches plan)))))
          (ask:message "Checking the new set of plugins...")
          (plugins:check! plan)
          (plugins:write-plan! plan)
          (when (ask:y-or-n? (format "Wrote ~{~a~^, ~}~{; ~a~}. Restart Tuna to run it? " changes left))
            (ending:restart-tuna))))))

(commands:define-command (install [name (%read-available)])
  "Writes (use-plugin NAME) into init.ss and loads NAME at once, from the first source that holds it."
  (plugins:install! name)
  (ask:message (format "Installed ~a" name)))

(commands:define-command (update [name (%read-running "Update plugin: " %from-git?)])
  "Moves NAME to the newest commit of its branch, writing the commit on its line, after checking that the new set compiles; it runs when Tuna restarts."
  (%apply! (plugins:plan-update name)))

(commands:define-command (update-source [name (%read-source)])
  "Moves the source NAME to the newest commit of its branch, after checking that the new set compiles; each plugin line its new commit contains follows it again."
  (%apply! (plugins:plan-update-source name)))

(commands:define-command (update-all)
  "Moves every source and plugin that is not pinned to the newest commit of its branch, within what this Tuna can run, after checking that the new set compiles; it runs when Tuna restarts."
  (%apply! (plugins:plan-update-all)))

(commands:define-command (go-back [(name commit) (let ([name (%read-running "Go back with plugin: " %from-git?)])
                                                    (values name (%read-commit name)))])
  "Writes COMMIT and (pin) on NAME's line, so NAME runs at COMMIT from the next start and no update moves it; deleting (pin) lets it follow again."
  (%apply! (plugins:plan-go-back name commit)))

(commands:define-command (remove [name (%read-running "Remove plugin: " (lambda (entry) (string=? (plugins:entry-reason entry) "a line in init.ss")))])
  "Comments out NAME's line in init.ss; NAME stops loading when Tuna restarts, unless a plugin still imports it, and its files stay until plugin-commands:remove-unused."
  (plugins:remove! name)
  (when (ask:y-or-n? (format "Commented out ~a's line. Restart Tuna to stop it? " name))
    (ending:restart-tuna)))

(commands:define-command (remove-unused)
  "Deletes the fetched plugins and libraries no line of this configuration reaches and no running Tuna uses, and the compiled code of configurations whose file is gone."
  (ask:message (format "Removed ~a unused folders" (plugins:remove-unused!))))

(define (%pad s n) (if (>= (string-length s) n) s (string-append s (make-string (- n (string-length s)) #\space))))

(define (%rows)
  (let* ([entries (plugins:entries)]
         [cells (map (lambda (entry)
                       (list (symbol->string (plugins:entry-name entry)) (plugins:entry-source entry)
                             (%short (plugins:entry-commit entry)) (plugins:entry-reason entry)
                             (let ([also (plugins:entry-also-in entry)]) (if (null? also) "" (format "also in ~a" (%names also))))))
                     entries)]
         [rows (cons '("Plugin" "From" "Commit" "Loaded because" "") cells)]
         [widths (map (lambda (i) (apply max (map (lambda (row) (string-length (list-ref row i))) rows))) '(0 1 2 3))])
    (apply string-append
      (map (lambda (row)
             (string-append (apply string-append (map (lambda (cell width) (string-append (%pad cell width) "  ")) (list-head row 4) widths))
                            (list-ref row 4) "\n"))
           rows))))

;; The text sits inside the buffer's one node, between its two ends.
(define (%show-rows! b)
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) (%rows)))

(commands:define-command (refresh)
  "Lists again the plugins this Tuna runs."
  (let ([b (buffers:find "*Plugins*")])
    (when b (%show-rows! b))))

(commands:define-command (list-plugins)
  "Shows *Plugins*: each plugin this Tuna runs, where it comes from, its commit, why it loaded, and the later sources holding it too."
  (let ([b (or (buffers:find "*Plugins*") (buffers:make "*Plugins*" ""))])
    (modes:set-major-mode mode b)
    (%show-rows! b)
    (layout:display-buffer b)))

(hooks:add! mode-hook (lambda () (options:set-local! buffers:revert-function refresh)))

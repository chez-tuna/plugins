(import (tuna) (test) (test-runner) (plugins) (options) (ask) (commands) (buffers) (document) (plugin-commands) (plugins-test))

(define (who-plugin name who) (plugins-test:plugin-file name `((define (who) ,who))))

(define c1 (plugins-test:commit! "set" (list (who-plugin "alpha" "a1") (who-plugin "beta" "b1"))))
(define c2 (plugins-test:commit! "set" (list (who-plugin "alpha" "a2"))))
(define url (plugins-test:remote-url "set"))

(define (configuration-forms)
  (call-with-input-file (plugins-test:configuration-path)
    (lambda (p) (let loop () (let ([x (read p)]) (if (eof-object? x) '() (cons x (loop))))))))

(define (line name)
  (find (lambda (form) (and (pair? form) (eq? (car form) 'use-plugin) (eq? (cadr form) name))) (configuration-forms)))

(define said '())
(define (note! x) (set! said (append said (list x))))
(define (take-said!) (let ([s said]) (set! said '()) s))

(define choices '())

(options:set! ask:choice-reader
  (lambda (question offered)
    (note! question)
    (set! choices offered)
    (let ([pick (car %picks)])
      (set! %picks (cdr %picks))
      (let ([found (find (lambda (c) (equal? (if (vector? c) (vector-ref c 0) (car c)) pick)) offered)])
        (if (vector? found) (vector-ref found 1) (cdr found))))))
(define %picks '())
(define (picking! . labels) (set! %picks labels))

(options:set! ask:y-or-n-reader (lambda (question) (note! question) #f))
(options:set! ask:message-writer (lambda (text) (note! text)))

(plugins-test:load-configuration! `((import (tuna)) (source set (git ,url) (commit ,c1))))

(define (labels) (map (lambda (c) (if (vector? c) (vector-ref c 0) (car c))) choices))

(test "install offers every plugin the sources hold that Tuna does not run, writes (use-plugin NAME), loads it at once and says so"
  (picking! "alpha")
  (commands:run plugin-commands:install)
  (check (member "alpha" (labels)))
  (check (member "beta" (labels)))
  (check (not (member "plugins" (labels))))
  (check-equal? '(use-plugin alpha) (line 'alpha))
  (check (member '(alpha) (loaded-modules)))
  (check-equal? '("Install plugin: " "Installed alpha") (take-said!)))

(test "update offers the plugins from git, checks the new set, writes the newest commit on the line and asks to restart"
  (picking! "alpha")
  (commands:run plugin-commands:update)
  (check-equal? `(use-plugin alpha (commit ,c2)) (line 'alpha))
  (check-equal? (list "Update plugin: " "Checking the new set of plugins..."
                      (format "Wrote plugin alpha: ~a. Restart Tuna to run it? " (substring c2 0 8)))
    (take-said!))
  (check-equal? "a1" (alpha:who)))

(test "update-source moves a source, and the lines its new commit contains follow it again"
  (picking! "set")
  (commands:run plugin-commands:update-source)
  (check-equal? '(use-plugin alpha) (line 'alpha))
  (check-equal? (list "Update source: " "Checking the new set of plugins..."
                      (format "Wrote source set: ~a, plugin alpha: follows its source again. Restart Tuna to run it? " (substring c2 0 8)))
    (take-said!)))

(test "update-all with nothing newer says so and writes nothing"
  (let ([before (configuration-forms)])
    (commands:run plugin-commands:update-all)
    (check-equal? before (configuration-forms))
    (check-equal? '("Nothing to change") (take-said!))))

(test "go-back offers the commits that changed the plugin's folder, newest first, and writes the commit and (pin)"
  (picking! "alpha" (substring c1 0 8))
  (commands:run plugin-commands:go-back)
  (check-equal? (list (substring c2 0 8) (substring c1 0 8)) (labels))
  (check-equal? `(use-plugin alpha (commit ,c1) (pin)) (line 'alpha))
  (check-equal? (list "Go back with plugin: " "Go back with alpha to: " "Checking the new set of plugins..."
                      (format "Wrote plugin alpha: ~a, plugin alpha: pinned. Restart Tuna to run it? " (substring c1 0 8)))
    (take-said!)))

(test "update-all leaves a pinned line and says so"
  (commands:run plugin-commands:update-all)
  (check-equal? '("Nothing to change; alpha is pinned") (take-said!)))

(test "list shows each plugin Tuna runs, where it comes from, the commit it runs at and why it loaded"
  (commands:run plugin-commands:list-plugins)
  (let* ([b (buffers:find "*Plugins*")] [text (document:text (buffers:document b) 1 (- (document:length (buffers:document b)) 1))])
    (check (plugins-test:contains? text "Plugin"))
    (check (plugins-test:contains? text "source set"))
    (check (plugins-test:contains? text (substring c1 0 8)))
    (check (plugins-test:contains? text "a line in init.ss"))))

(test "remove comments out the line, keeps the plugin running, and asks to restart"
  (picking! "alpha")
  (commands:run plugin-commands:remove)
  (check-equal? #f (line 'alpha))
  (check (plugins-test:contains? (plugins-test:read-file (plugins-test:configuration-path)) "#;(use-plugin alpha"))
  (check (member '(alpha) (loaded-modules)))
  (check-equal? '("Remove plugin: " "Commented out alpha's line. Restart Tuna to stop it? ") (take-said!)))

;; The test run's store is shared by every test, so the deleting itself
;; is tested on a store of its own, in the plugin manager's tests.
(test "remove-unused says how many folders it deleted"
  (override-set! plugins:remove-unused! (lambda () 3))
  (commands:run plugin-commands:remove-unused)
  (override-remove! plugins:remove-unused!)
  (check-equal? '("Removed 3 unused folders") (take-said!)))

(test "an update that would change where a plugin Tuna runs comes from asks first, and writes nothing when told no"
  (let ([m1 (plugins-test:commit! "minad" (list (who-plugin "consult" "minad's consult")))])
    (plugins-test:load-configuration!
      `((import (tuna)) (source set (git ,url) (commit ,c2)) (source minad (git ,(plugins-test:remote-url "minad")) (commit ,m1)) (import (consult))))
    (take-said!)
    (plugins-test:commit! "set" (list (who-plugin "consult" "set's consult")))
    (let ([before (plugins-test:read-file (plugins-test:configuration-path))])
      (picking! "set")
      (commands:run plugin-commands:update-source)
      (check-equal? '("Update source: " "consult would come from set, not minad; continue? ") (take-said!))
      (check-equal? before (plugins-test:read-file (plugins-test:configuration-path))))))

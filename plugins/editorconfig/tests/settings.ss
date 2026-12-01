(import (tuna) (test) (test-runner) (hooks) (options) (ask) (document) (buffers) (commands) (plugins) (modes) (auto-mode) (files) (views) (indentation)
        (go) (python) (chez-scheme) (editorconfig) (editorconfig-test project))

(options:set! ask:message-writer (lambda (text) (void)))

(define write-file! editorconfig-test/project:write-file!)
(define home-file editorconfig-test/project:home-file)

(define (visit name text)
  (write-file! name text)
  (files:visit (home-file name)))

(define (settings b)
  (buffers:with-buffer b
    (list (indentation:use-tabs?) (indentation:step) (views:tab-width) (files:require-final-newline)
          (files:trim-trailing-whitespace?))))

;; What the user does by a command, a key or M-: runs as (repl).
(define (as-user thunk) (call-as-owner (plugins:repl-owner) thunk))

(define (local-settings b)
  (buffers:with-buffer b
    (map options:local?
         (list indentation:use-tabs? indentation:step views:tab-width files:require-final-newline files:trim-trailing-whitespace?))))

(test "visiting a file sets its indentation, tab width, final newline and trimming locally from its properties"
  (write-file! "p/.editorconfig"
    (string-append "root = true\n[*]\nindent_style = tab\nindent_size = 3\ntab_width = 6\n"
                   "insert_final_newline = true\ntrim_trailing_whitespace = true\nunknown = 1\n"))
  (let ([b (visit "p/a.txt" "a\n")])
    (check-equal? '(#t 3 6 #t #t) (settings b))
    (check-equal? '(#t #t #t #t #t) (local-settings b))
    (check-equal? '(("indent_size" . "3") ("indent_style" . "tab") ("insert_final_newline" . "true") ("tab_width" . "6")
                    ("trim_trailing_whitespace" . "true") ("unknown" . "1"))
      (editorconfig:properties b)))
  (write-file! "q/.editorconfig" "root = true\n[*]\nindent_style = space\ninsert_final_newline = false\ntrim_trailing_whitespace = false\n")
  (let ([b (visit "q/a.txt" "a\n")])
    (check-equal? '(#f 4 8 #f #f) (settings b))
    (check-equal? '(#t #f #f #t #t) (local-settings b)))
  (let ([scratch (buffers:make "scratch" "")])
    (check-equal? '() (editorconfig:properties scratch))
    (check-equal? '(#f #f #f #f #f) (local-settings scratch))))

(test "values that are not whole numbers above zero, and styles that are neither tab nor space, are ignored"
  (write-file! "bad/.editorconfig" "root = true\n[*]\nindent_style = tabs\nindent_size = 0\ntab_width = four\n")
  (check-equal? '(#f #f #f #f #f) (local-settings (visit "bad/a.txt" "a\n"))))

(test "with no tab_width a tab style takes the tab width from indent_size and a space style does not; indent_size = tab gives the step the tab width and tabs"
  (write-file! "tabs/.editorconfig"
    (string-append "root = true\n[a.txt]\nindent_style = tab\nindent_size = 5\n[b.txt]\nindent_style = space\nindent_size = 5\n"
                   "[c.txt]\nindent_size = tab\ntab_width = 3\n[d.txt]\nindent_size = tab\n"))
  (check-equal? '(#t 5 5 #f #f) (settings (visit "tabs/a.txt" "a\n")))
  (check-equal? '(#f 5 8 #f #f) (settings (visit "tabs/b.txt" "b\n")))
  (check-equal? '(#t 3 3 #f #f) (settings (visit "tabs/c.txt" "c\n")))
  (check-equal? '(#t 8 8 #f #f) (settings (visit "tabs/d.txt" "d\n"))))

(test "a file's settings beat a mode's convention, the step guess and the test's own mode hook, and outlast a change of major mode"
  (write-file! "modes/.editorconfig" "root = true\n[*]\nindent_style = space\nindent_size = 4\n")
  (let ([go (visit "modes/main.go" "package main\n")])
    (check-equal? go:mode (modes:major-mode go))
    (check-equal? '(#f 4) (list-head (settings go) 2)))
  (check-equal? 4 (list-ref (settings (visit "modes/lib.sls" "(library (lib) (export) (import (chezscheme)))\n")) 1))
  (let ([own (lambda () (options:set-local! indentation:step 7))])
    (hooks:add! python:mode-hook own)
    (let ([py (visit "modes/guessed.py" "def f():\n  return 1\n")])
      (check-equal? python:mode (modes:major-mode py))
      (check-equal? 4 (list-ref (settings py) 1))
      (modes:set-major-mode modes:fundamental py)
      (check-equal? '(#f 4) (list-head (settings py) 2)))
    (hooks:remove! python:mode-hook own)))

(define (no-wrap buffer properties)
  (if (equal? (assoc "max_line_length" properties) '("max_line_length" . "off"))
      (list (cons views:wrap-lines #f))
      '()))

(test "an entry added to editorconfig:converters has its pairs set, and removing a built-in entry stops its settings"
  (write-file! "conv/.editorconfig" "root = true\n[*]\nmax_line_length = off\ninsert_final_newline = true\n")
  (hooks:add! editorconfig:converters no-wrap)
  (let ([b (visit "conv/a.txt" "a\n")])
    (check-equal? '(#f #t) (buffers:with-buffer b (list (views:wrap-lines) (files:require-final-newline))))
    (hooks:remove! editorconfig:converters editorconfig:final-newline-settings)
    (editorconfig:reapply b)
    (check-equal? '(#f #f) (buffers:with-buffer b (list (views:wrap-lines) (options:local? files:require-final-newline)))))
  (hooks:remove! editorconfig:converters no-wrap)
  (hooks:add! editorconfig:converters editorconfig:final-newline-settings))

(define (own-step buffer properties) (list (cons indentation:step 7)))

(test "an entry the configuration adds to editorconfig:converters runs after the plugin's own, so its pair for an option wins, as a file-local value"
  (write-file! "own/.editorconfig" "root = true\n[*]\nindent_size = 5\n")
  (hooks:add! editorconfig:converters own-step)
  (let ([b (visit "own/a.txt" "a\n")])
    (check-equal? 7 (list-ref (settings b) 1))
    (buffers:with-buffer b (as-user (lambda () (options:set-local! indentation:step 9))))
    (check-equal? 9 (list-ref (settings b) 1))
    (buffers:with-buffer b (as-user (lambda () (options:unset-local! indentation:step)))))
  (hooks:remove! editorconfig:converters own-step))

(test "editorconfig:reapply reads the files again: a changed value is set and one no longer given is taken back"
  (write-file! "again/.editorconfig" "root = true\n[*]\nindent_size = 2\ntab_width = 4\n")
  (let ([b (visit "again/a.txt" "a\n")])
    (check-equal? '(2 4) (list (list-ref (settings b) 1) (list-ref (settings b) 2)))
    (write-file! "again/.editorconfig" "root = true\n[*]\nindent_size = 6\n")
    (editorconfig:reapply b)
    (check-equal? '(6 8) (list (list-ref (settings b) 1) (list-ref (settings b) 2)))
    (check-equal? '(#f #t #f #f #f) (local-settings b))))

(test "writing a buffer to a file under another .editorconfig sets that file's settings after that first write, which keeps the old ones"
  (write-file! "from/.editorconfig" "root = true\n[*]\nindent_size = 2\n")
  (write-file! "to/.editorconfig" "root = true\n[*]\nindent_size = 5\ntrim_trailing_whitespace = true\n")
  (let ([b (visit "from/a.txt" "a  \nb\n")])
    (files:write-file (home-file "to/a.txt") b)
    (check-equal? "a  \nb\n" (editorconfig-test/project:read-file "to/a.txt"))
    (test-runner:wait-until (lambda () (= 5 (list-ref (settings b) 1))))
    (check-equal? '(("indent_size" . "5") ("trim_trailing_whitespace" . "true")) (editorconfig:properties b))
    (buffers:replace! b 1 1 "#")
    (files:save-buffer b)
    (check-equal? "#a\nb\n" (editorconfig-test/project:read-file "to/a.txt"))))

(test "a malformed .editorconfig is reported and the visit goes on with no settings from it"
  (write-file! "broken/.editorconfig" "root = true\n[*]\nindent_size = 2\nnonsense\n")
  (write-file! "broken/a.txt" "a\n")
  (let* ([b #f]
         [reports (test-runner:reports-during (lambda () (set! b (files:visit (home-file "broken/a.txt")))))])
    (check-equal? (list (format "~a:4: \"nonsense\" is not a section, a pair or a comment" (home-file "broken/.editorconfig")))
      (map condition-message reports))
    (check-equal? '(#f #f #f #f #f) (local-settings b))
    (check-equal? "a\n" (document:text (buffers:document b)))
    (buffers:kill! b)))

(test "unloading editorconfig takes back every local it set, and loading it sets them in files already open"
  (write-file! "load/.editorconfig" "root = true\n[*]\nindent_size = 3\ntrim_trailing_whitespace = true\n")
  (let ([b (visit "load/a.txt" "a\n")])
    (check-equal? '(#f #t #f #f #t) (local-settings b))
    (unload-owner! (module-owner '(editorconfig)))
    (check-equal? '(#f #f #f #f #f) (local-settings b))
    (load-module! '(editorconfig))
    (test-runner:wait-until (lambda () (equal? '(#f #t #f #f #t) (local-settings b))))
    (check-equal? '(#f 3 8 #f #t) (settings b))))

(define (reload-and-reread! b)
  (reload-modules! '((editorconfig)))
  (test-runner:wait-until (lambda () (pair? (editorconfig:properties b)))))

(test "a reload of unchanged editorconfig changes no value, with a mode's, the file's and the user's own values in one buffer"
  (write-file! "unchanged/.editorconfig" "root = true\n[*]\nindent_style = space\nindent_size = 5\ntab_width = 4\ninsert_final_newline = false\n")
  (let ([go (visit "unchanged/main.go" "package main\n")])
    (buffers:with-buffer go (as-user (lambda () (options:set-local! views:tab-width 3))))
    (let ([before (settings go)])
      (check-equal? '(#f 5 3 #f #f) before)
      (reload-and-reread! go)
      (check-equal? before (settings go))
      (reload-and-reread! go)
      (check-equal? before (settings go)))
    (buffers:with-buffer go (as-user (lambda () (options:unset-local! views:tab-width))))))

(test "the user's own change beats the file's, before and after a reload, and unsetting it gives the file's back"
  (write-file! "user/.editorconfig" "root = true\n[*]\nindent_size = 5\n")
  (let ([b (visit "user/a.txt" "a\n")])
    (buffers:with-buffer b (as-user (lambda () (options:set-local! indentation:step 9))))
    (check-equal? 9 (list-ref (settings b) 1))
    (reload-and-reread! b)
    (check-equal? 9 (list-ref (settings b) 1))
    (buffers:with-buffer b (as-user (lambda () (options:unset-local! indentation:step))))
    (check-equal? 5 (list-ref (settings b) 1))))

(test "editorconfig:reapply run as a command sets the file's values as editorconfig's: an unload takes them back"
  (write-file! "command/.editorconfig" "root = true\n[*]\nindent_style = tab\nindent_size = 3\ntab_width = 6\ninsert_final_newline = true\ntrim_trailing_whitespace = true\n")
  (let ([b (visit "command/a.txt" "a\n")])
    (commands:run editorconfig:reapply b)
    (check-equal? '(#t #t #t #t #t) (local-settings b))
    (unload-owner! (module-owner '(editorconfig)))
    (check-equal? '(#f #f #f #f #f) (local-settings b))
    (load-module! '(editorconfig))
    (test-runner:wait-until (lambda () (equal? '(#t #t #t #t #t) (local-settings b))))))

(test "a key removed from .editorconfig, then editorconfig:reapply run as a command, takes its value back"
  (write-file! "removed/.editorconfig" "root = true\n[*]\nindent_size = 3\ntab_width = 6\n")
  (let ([b (visit "removed/a.txt" "a\n")])
    (commands:run editorconfig:reapply b)
    (write-file! "removed/.editorconfig" "root = true\n[*]\nindent_size = 3\n")
    (commands:run editorconfig:reapply b)
    (check-equal? '(#f #t #f #f #f) (local-settings b))
    (check-equal? '(#f 3 8 #f #f) (settings b))))

(test "a temporary visit, as a picker's preview makes, gets no settings, even when editorconfig loads while it is open"
  (write-file! "preview/.editorconfig" "root = true\n[*]\nindent_size = 6\n")
  (write-file! "preview/a.txt" "a\n")
  (write-file! "preview/b.txt" "b\n")
  (let* ([other (visit "preview/b.txt" "b\n")] [b (files:visit-temporarily (home-file "preview/a.txt"))]
         [third (visit "preview/c.txt" "c\n")])
    (check-equal? '(#f #f #f #f #f) (local-settings b))
    (reload-modules! '((editorconfig)))
    (test-runner:wait-until
      (lambda ()
        (and (equal? '(#f #t #f #f #f) (local-settings other))
             (equal? '(#f #t #f #f #f) (local-settings third)))))
    ;; A read the load started for the preview would have ended by the
    ;; time another read, begun after it, has.
    (editorconfig:reapply other)
    (check-equal? '(#t (#f #f #f #f #f)) (list (files:temporary? b) (local-settings b)))
    (buffers:kill! b)))

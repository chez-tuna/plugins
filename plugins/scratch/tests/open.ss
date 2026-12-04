(import (tuna) (test) (test-runner) (test-user) (options) (ask) (commands) (buffers) (document) (views) (layout)
        (modes) (files) (undo-log) (hooks) (tables) (buffer-picker) (scratch) (scratch-test kept))

;; The test home is under /tmp, where undo-log keeps no log by default.
(options:set! undo-log:keep-log? (lambda (path) #t))

(tables:define-table keymap "Keys.")
(hooks:define-hook hook "Setup.")
(modes:define-major-mode notes-mode (keymap keymap) (hook hook))
(modes:define-major-mode own-mode (keymap keymap) (hook hook) (plugin-only #t))

(test-runner:wait-until (lambda () (buffers:find "*scratch*")))

(define (shown) (views:buffer (layout:selected-view)))

(define (shown-name) (buffers:name (shown)))

(define (open! prefix)
  (parameterize ([commands:prefix-argument prefix]) (commands:run scratch:open))
  (test-user:settle))

(define (show! b)
  (layout:switch-to-buffer b)
  (test-user:settle))

(define (in-view thunk) (views:call-with-view (layout:selected-view) thunk))

(define (text b) (document:text (buffers:document b)))

(define kept-files scratch-test/kept:kept-files)
(define id-of scratch-test/kept:id-of)
(define files-of scratch-test/kept:files-of)

(test "at start *scratch* is a scratch buffer, empty, unmodified and plain"
  (let ([b (buffers:find "*scratch*")])
    (check (scratch:scratch? b))
    (check-equal? '("" #f modes:fundamental) (list (text b) (buffers:modified? b) (modes:major-mode b)))))

(test "scratch:open with no prefix shows the scratch buffer used last; C-u and - show a new one"
  (show! (buffers:make "notes" ""))
  (open! #f)
  (check-equal? "*scratch*" (shown-name))
  (open! '(4))
  (check-equal? "*scratch*<2>" (shown-name))
  (check (scratch:scratch? (shown)))
  (open! '-)
  (check-equal? "*scratch*<3>" (shown-name)))

(test "plain scratch:open after using *scratch*<2> returns to it, not to *scratch*"
  (show! (buffers:find "*scratch*<2>"))
  (show! (buffers:find "notes"))
  (open! #f)
  (check-equal? "*scratch*<2>" (shown-name)))

(test "C-u N shows the scratch buffer named *scratch*<N>, made when there is none; C-u 1 is *scratch*"
  (open! 3)
  (check-equal? "*scratch*<3>" (shown-name))
  (open! 1)
  (check-equal? "*scratch*" (shown-name))
  (open! 5)
  (check-equal? "*scratch*<5>" (shown-name))
  (check (scratch:scratch? (shown))))

(test "a buffer of another kind holding the name pushes C-u N's new scratch buffer to the next free name"
  (show! (buffers:make "*scratch*<7>" ""))
  (open! 7)
  (check-equal? "*scratch*<7><2>" (shown-name))
  (check (scratch:scratch? (shown)))
  (check (not (scratch:scratch? (buffers:find "*scratch*<7>")))))

(test "a scratch buffer stays one when renamed, and a plain buffer is none"
  (let ([b (scratch:make "*draft*")])
    (buffers:rename! b "*renamed*")
    (check (scratch:scratch? b))
    (check (not (scratch:scratch? (buffers:find "notes"))))
    (check (not (scratch:scratch? 'x)))))

(test "scratch:make makes a scratch buffer under a free name in the mode given, not shown; it refuses a name that is not a string and a mode that is not one"
  (let ([b (scratch:make "*scratch*" notes-mode)])
    (check-equal? "*scratch*<4>" (buffers:name b))
    (check-equal? notes-mode (modes:major-mode b))
    (check (not (eq? b (shown)))))
  (check-raises (test-runner:raised-with 'scratch:make "not a string") (scratch:make 'x))
  (check-raises (test-runner:raised-with 'scratch:make "not a major mode") (scratch:make "x" 'no-such-mode)))

(test "a new scratch buffer holds scratch:initial-text, unmodified, in scratch:mode"
  (options:with ([scratch:initial-text "notes:\n"] [scratch:mode notes-mode])
    (let ([b (scratch:make "*init*")])
      (check-equal? (list "notes:\n" #f notes-mode) (list (text b) (buffers:modified? b) (modes:major-mode b))))))

(test "scratch:new-like-current shows a new scratch buffer in the current buffer's mode, holding the region's text"
  (let ([source (buffers:make "source" "alpha beta gamma")])
    (modes:set-major-mode notes-mode source)
    (show! source)
    (views:set-point! (layout:selected-view) 7)
    (views:set-mark! (layout:selected-view) 11)
    (in-view (lambda () (commands:run scratch:new-like-current)))
    (test-user:settle)
    (check (scratch:scratch? (shown)))
    (check-equal? (list "beta" #t notes-mode) (list (text (shown)) (buffers:modified? (shown)) (modes:major-mode (shown))))))

(test "scratch:new-like-current with no region is empty, and from a plugin-only mode is in scratch:mode"
  (let ([source (buffers:make "plugin-only" "text")])
    (modes:set-major-mode own-mode source)
    (show! source)
    (in-view (lambda () (commands:run scratch:new-like-current)))
    (test-user:settle)
    (check (scratch:scratch? (shown)))
    (check-equal? '("" #f modes:fundamental) (list (text (shown)) (buffers:modified? (shown)) (modes:major-mode (shown))))))

(test "killing a modified scratch buffer asks first, and the kill deletes its kept files"
  (let* ([b (scratch:make "*doomed*")] [id (id-of "*doomed*")] [asked '()])
    (buffers:replace! b 1 1 "kept text")
    (test-user:settle)
    (test-runner:wait-until (lambda () (= 2 (length (files-of id)))))
    (options:with ([ask:multiple-choice-reader (lambda (question options) (set! asked (cons question asked)) 'no)])
      (commands:run buffer-picker:kill-buffer b))
    (check-equal? '("Buffer *doomed* has unsaved text; kill anyway? ") asked)
    (check (buffers:live? b))
    (check-equal? 2 (length (files-of id)))
    (options:with ([ask:multiple-choice-reader (lambda (question options) 'yes)])
      (commands:run buffer-picker:kill-buffer b))
    (check (not (buffers:live? b)))
    (test-runner:wait-until (lambda () (null? (files-of id))))))

(test "writing a scratch buffer to a file makes it a file buffer, which leaves the scratch buffers and their kept files, and undo-log keeps its edits from then on"
  (let* ([b (scratch:make "*to-save*")] [id (id-of "*to-save*")] [path (string-append (getenv "HOME") "/saved.txt")])
    (buffers:replace! b 1 1 "saved text\n")
    (test-user:settle)
    (test-runner:wait-until (lambda () (= 2 (length (files-of id)))))
    (options:with ([ask:file-name-reader (lambda (question . folder) "~/saved.txt")])
      (buffers:with-buffer b (commands:run files:save-buffer)))
    (test-user:settle)
    (check (not (scratch:scratch? b)))
    (check-equal? path (files:path b))
    (check-equal? "saved text\n" (call-with-input-file path get-string-all))
    (test-runner:wait-until (lambda () (null? (files-of id))))
    (buffers:replace! b 1 1 "more ")
    (test-user:settle)
    (let ([root (string-append (getenv "HOME") "/.local/share/tuna/undo-log")])
      (test-runner:wait-until
        (lambda ()
          (and (file-directory? root)
               (let ([entries (directory-list root)])
                 (and (pair? entries) (file-exists? (string-append root "/" (car entries) path ".ss"))))))))))

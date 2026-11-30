#!tuna
(import (test-runner) (hooks) (options) (ask) (buffers) (document) (modes) (languages) (runs) (treesit) (treesit-install)
        (treesit-test))

(define %told '())
(define %run #f)
(define %end #f)

;; Building through treesit-install tests the declaration's URL, commit
;; and folder as a user's first buffer of the language uses them. A build
;; that cannot start, for want of git or a C compiler, says so and starts
;; no run; there is then no grammar to colour with, so the check is
;; skipped with what treesit-install said.
(define (runs-become mode text expected)
  (let* ([language (languages:of mode)]
         [file (treesit:grammar-file (languages:grammar-of language))]
         [b (buffers:make (buffers:free-name "b") text)])
    (set! %told '())
    (set! %run #f)
    (set! %end #f)
    (options:with ([treesit-install:when-missing (treesit-install:missing always)])
      (modes:set-major-mode mode b))
    (test-runner:wait-until
      (lambda () (or (file-exists? file) (and %end (not (eqv? %end 0))) (and (not %run) (pair? %told)))))
    (cond
      [(file-exists? file) (treesit-test:runs-become b expected)]
      [(not %run) (printf "skipped: ~a\n" (car %told))]
      [else
       (errorf 'treesit-install-test/installed:runs-become "~a:\n~a" (car %told) (document:text (buffers:document %run)))])))

;; A build's messages would reach standard error and fail the test, so
;; they are kept for the check to report instead.
(options:set! ask:message-writer (lambda (text) (set! %told (cons text %told))))
(hooks:add! runs:started (lambda (b) (set! %run b)))
(hooks:add! runs:ended (lambda (b end) (when (eq? b %run) (set! %end end))))

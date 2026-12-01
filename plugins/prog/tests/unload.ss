(import (tuna) (test) (modes) (buffers) (files) (tables))

;; Loaded, not imported, so the test names neither module's definitions
;; once they unload.
(load-module! '(chez-scheme))

(define program (buffers:make "program.ss" "(display 1)\n"))

(modes:set-major-mode 'chez-scheme:mode program)

(define (final-newline?) (buffers:with-buffer program (files:require-final-newline)))

(define old (module-owner '(prog)))

(define language (module-owner '(chez-scheme)))

(test "unloading prog unloads the languages that import it first, and takes back its mode's entries and its local values; buffers keep their modes"
  (check-equal? #t (final-newline?))
  (unload-owner! old)
  (check-equal? '(#f #f) (map owner-live? (list old language)))
  (check-equal? '(#f #f #f) (map (lambda (t) (tables:ref t 'prog:mode #f)) (list modes:hooks modes:keymaps modes:lighters)))
  (check-equal? #f (final-newline?))
  (check-equal? 'chez-scheme:mode (modes:major-mode program)))

(test "loading a language again loads prog with it, and its buffers get prog's hook entries again"
  (load-module! '(chez-scheme))
  (check (not (eq? old (module-owner '(prog)))))
  (check-equal? '(chez-scheme:mode prog:mode) (modes:ancestry 'chez-scheme:mode))
  (check-equal? #t (final-newline?)))

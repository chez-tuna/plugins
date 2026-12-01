(import (tuna) (test) (modes) (buffers) (syntax))

;; Loaded, not imported, so the test names none of its definitions once
;; it unloads.
(load-module! '(chez-scheme))

(define old (module-owner '(syntax)))

(define language (module-owner '(chez-scheme)))

(define scheme (buffers:make "s.ss" "(a b)\n"))

(modes:set-major-mode 'chez-scheme:mode scheme)

(test "unloading syntax unloads the plugins that import it first, and they stay unloaded"
  (check-equal? 1 (length (syntax:openings scheme 2)))
  (unload-owner! old)
  (check-equal? '(#f #f) (map owner-live? (list old language)))
  (check-equal? #f (module-owner '(chez-scheme))))

;; A form's names are found when the form is evaluated, so the module
;; loads again before the form that uses it.
(load-module! '(syntax))

(test "a new instance has its own entries again; a language loaded again gives it its lexer, and the questions are answered as before"
  (check (not (eq? old (module-owner '(syntax)))))
  (check-equal? '("$%" #f) (list (syntax:mode-word-characters modes:fundamental) (syntax:lexer 'chez-scheme:mode)))
  (load-module! '(chez-scheme))
  (check (procedure? (syntax:lexer 'chez-scheme:mode)))
  (check-equal? 1 (length (syntax:openings scheme 2))))

(import (tuna) (test) (modes) (buffers) (editing) (auto-mode) (python))

(define old (module-owner '(python)))

(define code (buffers:make "code.py" "x = 1\n"))

(modes:set-major-mode python:mode code)

(define (dedents?) (buffers:with-buffer code (editing:delete-backward-dedents?)))

(test "unloading python takes back its language, so a .py file gets no mode from it, and its hook's local values; open buffers keep the mode's name"
  (check-equal? #t (dedents?))
  (unload-owner! old)
  (check-equal? #f (auto-mode:by-file-name code "/x/a.py"))
  (check-equal? #f (dedents?))
  (check-equal? 'python:mode (modes:major-mode code)))

;; A form's names are found when the form is evaluated, so the module
;; loads again before the form that uses it.
(load-module! '(python))

(test "a new instance chooses the mode again, and its hook reaches the buffers open in the mode"
  (check (not (eq? old (module-owner '(python)))))
  (check-equal? python:mode (auto-mode:by-file-name code "/x/a.py"))
  (check-equal? #t (dedents?)))

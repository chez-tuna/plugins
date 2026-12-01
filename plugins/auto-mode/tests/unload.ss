(import (tuna) (test) (modes) (files) (hooks) (python) (auto-mode))

(define (home-file name) (string-append (getenv "HOME") "/" name))

(define (visit name)
  (call-with-output-file (home-file name) (lambda (p) (put-string p "1\n")) 'replace)
  (modes:major-mode (files:visit (home-file name))))

(define old (module-owner '(auto-mode)))

(define other (make-owner '(other)))

(define asked '())

(call-as-owner other
  (lambda () (hooks:add! auto-mode:choosers (lambda (buffer name) (set! asked (cons name asked)) #f) -100)))

(test "unloading auto-mode takes back its entry in files:after-visit, so a visit leaves Fundamental"
  (check-equal? python:mode (visit "one.py"))
  (unload-owner! old)
  (check (owner-live? other))
  (check-equal? modes:fundamental (visit "two.py"))
  (check-equal? (list (home-file "one.py")) asked))

;; A form's names are found when the form is evaluated, so the module
;; loads again before the form that uses it.
(load-module! '(auto-mode))

(test "a new instance chooses modes for visits again; another owner's chooser stays until that owner unloads"
  (check (not (eq? old (module-owner '(auto-mode)))))
  (check-equal? python:mode (visit "three.py"))
  (check-equal? (home-file "three.py") (car asked))
  (unload-owner! other)
  (check-equal? python:mode (visit "four.py"))
  (check-equal? (home-file "three.py") (car asked)))

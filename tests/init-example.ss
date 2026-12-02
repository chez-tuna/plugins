(import (test) (test-runner))

(define plugins-folder (test-runner:plugins-folder))

(define example (string-append (path-parent plugins-folder) "/init.example.ss"))

(define not-in-example
  '(start console test-browser test-pi test-runner test-user machine sensors system-processes))

(define (file-data path)
  (let* ([text (call-with-input-file path get-string-all)]
         [p (open-string-input-port text)])
    (when (and (>= (string-length text) 6) (string=? (substring text 0 6) "#!tuna"))
      (get-line p))
    (let loop ([forms '()])
      (let ([form (read p)])
        (if (eof-object? form) (reverse forms) (loop (cons form forms)))))))

(define (spec-library spec)
  (if (and (pair? spec) (memq (car spec) '(only except prefix rename for)))
      (spec-library (cadr spec))
      spec))

(define (form-imports form)
  (cond
    [(and (pair? form) (eq? (car form) 'import)) (map spec-library (cdr form))]
    [(and (pair? form) (eq? (car form) 'library)) (apply append (map form-imports (cddr form)))]
    [else '()]))

(define (sls-files folder)
  (apply append
    (map (lambda (name)
           (let ([path (string-append folder "/" name)])
             (cond
               [(file-directory? path) (sls-files path)]
               [(string=? (path-extension path) "sls") (list path)]
               [else '()])))
         (directory-list folder))))

(define plugins
  (sort (lambda (a b) (string<? (symbol->string a) (symbol->string b)))
        (map string->symbol
             (filter (lambda (name) (file-exists? (format "~a/~a/src/~a.sls" plugins-folder name name)))
                     (directory-list plugins-folder)))))

(define (plugin-files plugin)
  (let ([src (format "~a/~a/src/~a" plugins-folder plugin plugin)])
    (cons (string-append src ".sls") (if (file-directory? src) (sls-files src) '()))))

(define (plugin-imports plugin)
  (filter (lambda (name) (and (memq name plugins) (not (eq? name plugin))))
          (map (lambda (library) (and (pair? library) (car library)))
               (apply append (map form-imports (apply append (map file-data (plugin-files plugin))))))))

(define imported (apply append (map plugin-imports plugins)))

(define example-plugins
  (map cadr (filter (lambda (form) (and (pair? form) (eq? (car form) 'use-plugin))) (file-data example))))

(test "every plugin no other plugin imports is loaded by the example configuration, unless it is not for users"
  (check-equal? '()
    (filter (lambda (plugin)
              (not (or (memq plugin imported) (memq plugin example-plugins) (memq plugin not-in-example))))
            plugins)))

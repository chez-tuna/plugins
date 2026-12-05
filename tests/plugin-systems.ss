(import (tuna) (test) (test-runner) (plugins-test) (plugins library-lines))

(define plugins (test-runner:plugins-folder))

(test "the plugins whose own code works on Linux only say so, and no other plugin names a system"
  (check-equal? '(machine sensors system-processes test-browser voice)
    (sort (lambda (a b) (string<? (symbol->string a) (symbol->string b)))
      (filter (lambda (name)
                (let ([file (format "~a/~a/tuna.manifest" plugins name)])
                  (let-values ([(lines systems) (read-manifest file (and (file-exists? file) (plugins-test:read-file file)))])
                    (not (runs-on? systems 'macos)))))
              (map string->symbol (filter (lambda (entry) (file-directory? (string-append plugins "/" entry)))
                                          (directory-list plugins)))))))

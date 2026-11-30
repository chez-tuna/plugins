(import (tuna) (test) (options) (ask) (projects) (projects-test trees))

(projects-test/trees:make!)

(define (sorted v) (list-sort string<? (vector->list v)))

(test "a folder collector gives the folders above the paths it is given, each once over all its calls"
  (let ([collect (projects:make-folder-collector)])
    (check-equal? '("a/" "a/b/") (sorted (collect (vector "a/b/c.ss" "a/d.ss" "e.ss"))))
    (check-equal? '("f/" "f/g/") (sorted (collect (vector "a/b/x.ss" "f/g/h.ss"))))
    (check-equal? '() (sorted (collect (vector "a/b/y.ss" "top.ss")))))
  (let ([collect (projects:make-folder-collector)])
    (check-equal? '("a/" "a/b/") (sorted (collect (vector "a/b/c.ss")))))
  (check-raises assertion-violation? ((projects:make-folder-collector) (list "a/b"))))

(define asked '())

(define (answer path)
  (lambda (question folder)
    (set! asked (cons (list question folder) asked))
    path))

(test "projects:find-or-ask gives the project holding a folder without asking"
  (set! asked '())
  (options:with ([ask:file-name-reader (answer "/nowhere")])
    (check-equal? (projects-test/trees:path "src/app/") (projects:root (projects:find-or-ask (projects-test/trees:path "src/app/lib")))))
  (check-equal? '() asked))

(test "outside a project projects:find-or-ask asks for a folder, starting in the folder given; a folder in no project is a project of itself, listed with find"
  (set! asked '())
  (let ([notes (projects-test/trees:path "notes/")])
    (options:with ([ask:file-name-reader (answer "~/notes/")])
      (let ([project (projects:find-or-ask notes)])
        (check-equal? (list (list "Project folder: " notes)) asked)
        (check-equal? notes (projects:root project))
        (check-equal? '("n.txt" "proj/.project" "proj/p.txt") (projects-test/trees:listed project))))
    (options:with ([ask:file-name-reader (answer "~/src/app/lib/")])
      (check-equal? (projects-test/trees:path "src/app/") (projects:root (projects:find-or-ask notes))))
    (options:with ([ask:file-name-reader (answer "n.txt")])
      (check-raises (lambda (c)
                      (and (error? c) (eq? 'projects:find-or-ask (condition-who c))
                           (equal? "~/notes/n.txt is not a folder" (apply format (condition-message c) (condition-irritants c)))))
                    (projects:find-or-ask notes)))))

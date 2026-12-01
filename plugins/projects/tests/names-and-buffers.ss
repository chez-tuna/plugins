(import (tuna) (test) (options) (buffers) (files) (projects) (projects-test trees))

(projects-test/trees:make!)

(define (project-of folder) (projects:find (projects-test/trees:path folder)))

(test "a project's name is its root's last folder name, unless its finder named it"
  (check-equal? "app" (projects:name (project-of "src/app/lib/deep")))
  (check-equal? "hg-thing" (projects:name (project-of "hg-thing/sub")))
  (check-equal? "shop" (projects:name (projects:make-project (projects-test/trees:path "notes") projects:list-with-find "shop")))
  (check-equal? "" (projects:name (projects:make-project "/" projects:list-with-find)))
  (check-raises assertion-violation? (projects:make-project (projects-test/trees:path "notes") projects:list-with-find 'shop))
  (check-raises assertion-violation? (projects:name "app")))

(test "a project's buffers are those whose folder projects:find places in a project of the same root"
  (let* ([a (files:visit (projects-test/trees:path "src/app/lib/a.ss"))]
         [inner (files:visit (projects-test/trees:path "src/app/libs/lib/lib.ss"))]
         [other (files:visit (projects-test/trees:path "hg-thing/a.txt"))]
         [app (project-of "src/app")])
    (check-equal? (list a inner) (filter (lambda (b) (memq b (list a inner other))) (projects:buffers app)))
    (check-equal? (list other) (filter (lambda (b) (memq b (list a inner other))) (projects:buffers (project-of "hg-thing"))))
    (options:with ([projects:merge-submodules? #f])
      (check-equal? (list a) (filter (lambda (b) (memq b (list a inner other))) (projects:buffers (project-of "src/app")))))
    (check-raises assertion-violation? (projects:buffers "app"))))

(test "a buffer whose folder finds no project belongs to each project whose root holds it, as a project of a folder in none has"
  (let* ([n (files:visit (projects-test/trees:path "notes/n.txt"))]
         [p (files:visit (projects-test/trees:path "notes/proj/p.txt"))]
         [notes (projects:make-project (projects-test/trees:path "notes") projects:list-with-find)]
         [home (projects:make-project (projects-test/trees:path "") projects:list-with-find)])
    (check-equal? (list n p) (filter (lambda (b) (memq b (list n p))) (projects:buffers notes)))
    (check-equal? (list n p) (filter (lambda (b) (memq b (list n p))) (projects:buffers home)))
    (check-equal? '() (filter (lambda (b) (memq b (list n p))) (projects:buffers (project-of "src/app"))))))

(test "projects:holds-folder? is the rule projects:buffers places a buffer's folder by: under the root, and in no other project"
  (let ([app (project-of "src/app")] [in (lambda (name) (projects-test/trees:path name))])
    (check (projects:holds-folder? app (in "src/app/lib/deep")))
    (check (projects:holds-folder? app (in "src/app/libs/lib/")))
    (check (not (projects:holds-folder? app (in "hg-thing/sub"))))
    (check (not (projects:holds-folder? app (in "src"))))
    (options:with ([projects:merge-submodules? #f])
      (check (not (projects:holds-folder? (project-of "src/app") (in "src/app/libs/lib")))))
    (check (projects:holds-folder? (projects:make-project (in "notes") projects:list-with-find) (in "notes/proj")))
    (check-raises assertion-violation? (projects:holds-folder? "app" (in "src/app")))
    (check-raises assertion-violation? (projects:holds-folder? app "src/app"))))

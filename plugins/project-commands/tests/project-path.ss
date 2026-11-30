(import (tuna) (test) (layout) (views) (buffers) (files) (hooks) (tables) (status-line) (status-line-test) (project-commands)
        (projects-test trees))

(projects-test/trees:make!)

(define (view) (layout:selected-view))

(define (shown) (status-line-test:segment-text (view) project-commands:project-path))

(define (visit! path) (layout:switch-to-buffer (files:visit (projects-test/trees:path path))))

(test "until its segment is placed the project's path is not shown"
  (visit! "src/app/lib/a.ss")
  (check-equal? #f (shown)))

(tables:set! status-line:segments project-commands:project-path (status-line:left 25))

(test "a file in a project shows the project's name and the file's path from the root"
  (visit! "src/app/lib/deep/b.ss")
  (check-equal? "app/lib/deep/b.ss" (shown))
  (visit! "src/app/README")
  (check-equal? "app/README" (shown)))

(test "a buffer with no file whose folder is in a project shows the project's name"
  (let* ([b (buffers:make "listing" "")]
         [folder (lambda (buffer) (and (eq? buffer b) (projects-test/trees:path "src/app/lib/")))])
    (hooks:add! files:directory-finders folder)
    (layout:switch-to-buffer b)
    (check-equal? "app" (shown))
    (hooks:remove! files:directory-finders folder)))

(test "a file in no project shows nothing"
  (visit! "notes/n.txt")
  (check-equal? "" (shown)))

(import (tuna) (test) (test-runner) (hooks) (options) (saved) (ask) (commands) (projects) (projects-test trees))

(for-each (lambda (name) (projects-test/trees:write-file! name ""))
          '("one/.hg/store" "one/lib/a.txt" "two/.hg/store" "plain/p.txt" "gone/.hg/store"))

(define (root name) (projects-test/trees:path name))

(define (answer path) (lambda (question folder) path))

(define (forget-all!) (saved:set! projects:known-roots '()))

(test "projects:find-or-ask puts the root of the project it gives first in projects:known-roots, once; projects:find remembers nothing"
  (forget-all!)
  (projects:find (root "one/lib"))
  (check-equal? '() (projects:known-roots))
  (projects:find-or-ask (root "one/lib"))
  (projects:find-or-ask (root "two"))
  (check-equal? (list (root "two/") (root "one/")) (projects:known-roots))
  (projects:find-or-ask (root "one"))
  (check-equal? (list (root "one/") (root "two/")) (projects:known-roots)))

(test "a project named at find-or-ask's question is remembered; a folder in no project is not, and is forgotten if it was known, with a message"
  (forget-all!)
  (let ([said '()])
    (options:with ([ask:message-writer (lambda (text) (set! said (cons text said)))])
      (options:with ([ask:file-name-reader (answer "~/two/")])
        (projects:find-or-ask (root "plain")))
      (check-equal? (list (root "two/")) (projects:known-roots))
      (saved:set! projects:known-roots (list (root "plain/") (root "two/")))
      (options:with ([ask:file-name-reader (answer "~/plain/")])
        (check-equal? (root "plain/") (projects:root (projects:find-or-ask (root "plain"))))))
    (check-equal? (list (root "two/")) (projects:known-roots))
    (check-equal? '("Project ~/plain/ not found; removed from list") said)))

(test "an entry of projects:known-excluded that returns true keeps its project out"
  (forget-all!)
  (let ([no-two (lambda (project) (string=? (projects:root project) (root "two/")))])
    (hooks:add! projects:known-excluded no-two)
    (projects:find-or-ask (root "two"))
    (projects:find-or-ask (root "one"))
    (hooks:remove! projects:known-excluded no-two))
  (check-equal? (list (root "one/")) (projects:known-roots)))

(test "projects:remember! and projects:forget! add and remove a root"
  (forget-all!)
  (projects:remember! (projects:find (root "one")))
  (projects:remember! (projects:find (root "two")))
  (projects:forget! (root "one/"))
  (projects:forget! (root "plain/"))
  (check-equal? (list (root "two/")) (projects:known-roots)))

(test "projects:forget-project reads a known root with ask:choice, written short, and forgets it; with none known it reports that none is"
  (saved:set! projects:known-roots (list (root "one/") (root "two/")))
  (let ([asked '()] [said '()])
    (options:with ([ask:choice-reader (lambda (question choices) (set! asked (list question choices)) (cdar choices))]
                   [ask:message-writer (lambda (text) (set! said (cons text said)))])
      (commands:run projects:forget-project))
    (check-equal? (list "Forget project: " (list (cons "~/one/" (root "one/")) (cons "~/two/" (root "two/")))) asked)
    (check-equal? '("Project ~/one/ removed from known projects") said))
  (check-equal? (list (root "two/")) (projects:known-roots))
  (forget-all!)
  (check-equal? '((projects:forget-project "no project is known"))
                (test-runner:shown-reports-during (lambda () (commands:run projects:forget-project)))))

(test "projects:cleanup-known forgets, once its job ends, the roots that are no longer folders, saying so for each"
  (saved:set! projects:known-roots (list (root "one/") (root "gone/") (root "nowhere/")))
  (projects-test/trees:run! "" "rm" "-r" (root "gone"))
  (let ([said '()])
    (options:set! ask:message-writer (lambda (text) (set! said (cons text said))))
    (projects:cleanup-known)
    (test-runner:wait-until (lambda () (equal? (list (root "one/")) (projects:known-roots))))
    (options:unset! ask:message-writer)
    (check-equal? '("Project ~/gone/ removed from known projects" "Project ~/nowhere/ removed from known projects") (reverse said))))

(test "projects:known-roots is saved data of a list of absolute folders ending in /; remember! and forget! check their arguments"
  (check (saved:saved? projects:known-roots))
  (check-raises assertion-violation? (saved:set! projects:known-roots 'x))
  (check-raises assertion-violation? (saved:set! projects:known-roots (list (root "one"))))
  (check-raises assertion-violation? (projects:remember! (root "one/")))
  (check-raises assertion-violation? (projects:forget! "one/")))

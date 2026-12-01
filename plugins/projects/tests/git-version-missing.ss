(import (tuna) (test) (projects) (projects-test trees))

(projects-test/trees:make!)

(test "when git version cannot start the listing ends with no paths, and processes reports why"
  (let* ([path (getenv "PATH")] [reported '()] [keep (lambda (next c) (set! reported (cons c reported)))])
    (putenv "PATH" (projects-test/trees:path "no-programs"))
    (advice-add! report keep)
    (let ([listed (projects-test/trees:listed-in "src/lib")])
      (advice-remove! report keep)
      (putenv "PATH" path)
      (check-equal? '() listed)
      (check-equal? '("cannot run git: No such file or directory") (map condition-message reported)))))

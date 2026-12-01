(import (tuna) (test) (projects) (projects-test trees) (projects-test fake-git))

(projects-test/trees:make!)
(projects-test/fake-git:use! "not a version")

(test "a version it cannot read counts as 0, so neither option is passed"
  (check-equal? '(".gitmodules" "lib.ss" "vendor/inner/inner.ss") (projects-test/trees:listed-in "src/lib"))
  (check-equal? '("ls-files -z -c -o --exclude-standard" "ls-files -z -c -o --exclude-standard" "version")
    (projects-test/fake-git:calls)))

(import (tuna) (test) (projects) (projects-test trees) (projects-test fake-git))

(projects-test/trees:make!)
(projects-test/fake-git:use! "git version 2.34.1")

(test "projects:list-with-git asks git its version once, and passes --deduplicate from git 2.31 and --sparse from 2.35"
  (check-equal? '(".gitignore" ".gitmodules" ".hidden" "README" "lib/a.ss" "lib/deep/b.ss" "libs/lib/.gitmodules" "libs/lib/lib.ss"
                  "libs/lib/vendor/inner/inner.ss" "notes.txt" "odd\nname" "pkg/go.mod" "pkg/main.go")
    (projects-test/trees:listed-in "src/app/libs/lib"))
  (check-equal? '("ls-files -z -c -o --exclude-standard --deduplicate" "ls-files -z -c -o --exclude-standard --deduplicate"
                  "ls-files -z -c -o --exclude-standard --deduplicate" "version")
    (projects-test/fake-git:calls))
  (projects-test/fake-git:forget-calls!)
  (check-equal? '(".gitmodules" "lib.ss" "vendor/inner/inner.ss") (projects-test/trees:listed-in "src/lib"))
  (check-equal? '("ls-files -z -c -o --exclude-standard --deduplicate" "ls-files -z -c -o --exclude-standard --deduplicate")
    (projects-test/fake-git:calls)))

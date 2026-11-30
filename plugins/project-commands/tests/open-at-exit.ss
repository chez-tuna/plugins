(import (tuna) (test) (test-user) (layout) (files) (completion) (completion-list) (project-commands)
        (completion-test picking) (projects-test trees))

(projects-test/trees:make!)

;; The file passes only if Tuna, ending with the read open, writes
;; nothing: the listing must stop while the plugins it uses are loaded.
(test "C-x p f left open when Tuna ends, its listing done, ends quietly"
  (layout:switch-to-buffer (files:visit (projects-test/trees:path "src/app/README")))
  (test-user:press! "C-x p f")
  (check (member "README" (completion-test/picking:choices))))

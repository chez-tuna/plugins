(import (tuna) (test) (test-user) (layout) (files) (completion) (completion-list) (project-commands)
        (completion-test picking) (projects-test trees))

(projects-test/trees:make!)

;; A git that never answers, first on the PATH, keeps the listing running
;; until Tuna ends.
(projects-test/trees:write-file! "slow-git/git" "#!/bin/sh\nexec sleep 600\n")
(projects-test/trees:run! "slow-git" "chmod" "+x" "git")
(putenv "PATH" (string-append (projects-test/trees:path "slow-git") ":" (getenv "PATH")))

;; The file passes only if Tuna, ending with the read open, writes
;; nothing: the listing must stop while the plugins it uses are loaded.
(test "C-x p f left open when Tuna ends, its listing still running, ends quietly"
  (layout:switch-to-buffer (files:visit (projects-test/trees:path "src/app/README")))
  (test-user:press! "C-x p f")
  (check (completion-test/picking:session)))

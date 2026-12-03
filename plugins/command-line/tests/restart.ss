(import (test) (test-runner))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (files))

(test "without +N, the file shown starts at its start, point and view, though the view last showed another file at its end"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (for-each
      (lambda (file)
        (let-values ([(status errors) (test-runner:run-file file home)])
          (check-equal? 0 status)
          (check-equal? "" errors)))
      '("restart/first.ss" "restart/second.ss"))))

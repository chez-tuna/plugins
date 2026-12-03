(import (tuna) (hooks) (ending) (ending-test session))

(define marker (string-append (getenv "HOME") "/restarted"))

(hooks:add! ending:questions (ending-test/session:noting-entry "Asked? "))

(if (file-exists? marker)
    (begin
      (ending-test/session:note! "started again")
      (exit))
    (begin
      (call-with-output-file marker (lambda (p) (void)))
      (restart)))

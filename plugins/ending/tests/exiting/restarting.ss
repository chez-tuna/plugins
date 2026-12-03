(import (tuna) (hooks) (options) (ask) (commands) (ending) (ending-test session))

(define marker (string-append (getenv "HOME") "/restarted"))

(options:set! ask:yes-or-no-reader (ending-test/session:noting #t))
(hooks:add! ending:questions (ending-test/session:noting-entry "Something is unsaved; restart anyway? "))

(if (file-exists? marker)
    (begin
      (ending-test/session:note! (format "started again with ~s" (command-line-arguments)))
      (exit))
    (begin
      (call-with-output-file marker (lambda (p) (void)))
      (commands:run ending:restart-tuna)))

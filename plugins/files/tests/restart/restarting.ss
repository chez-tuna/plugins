(import (tuna) (commands) (ending) (buffers) (files) (files-test session))

(define marker (files-test/session:home-path "restarted"))

(if (file-exists? marker)
    (begin
      (files-test/session:note! (format "started again with ~s" (command-line-arguments)))
      (exit))
    (begin
      (call-with-output-file marker (lambda (p) (void)))
      (buffers:replace! (files:visit (files-test/session:home-path "e.txt")) 1 1 "edit")
      (commands:run ending:restart-tuna)))

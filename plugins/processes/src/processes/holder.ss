(library-directories (read (open-string-input-port (car (command-line-arguments)))))
(import (processes running))
(hold! (cadr (command-line-arguments)))

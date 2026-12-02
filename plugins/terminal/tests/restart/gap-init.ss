(import (processes))
(options:set! processes:log-size 4096)
(use-plugin terminal
  (config
    (options:set! terminal:shell '("bash" "--norc" "--noprofile"))
    (options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))
    (options:set! terminal:save-interval 1000)))

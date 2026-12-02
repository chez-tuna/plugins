(use-plugin terminal
  (config
    (options:set! terminal:shell '("bash" "--norc" "--noprofile"))
    (options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))
    (options:set! terminal:save-interval 1000)
    (hooks:add! terminal:title-changed
      (lambda (b) (putprop 'restart 'titles (cons (terminal:title b) (getprop 'restart 'titles '())))))
    (hooks:add! terminal:bell (lambda (b) (putprop 'restart 'bells (+ 1 (getprop 'restart 'bells 0)))))))

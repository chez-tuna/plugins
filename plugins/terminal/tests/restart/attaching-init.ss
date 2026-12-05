(import (tuna) (processes))

(use-plugin terminal
  (config
    (options:set! terminal:shell '("bash" "--norc" "--noprofile"))
    (options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))
    ;; The first reattach waits for the test, so its input meets a restored
    ;; terminal whose program is not attached yet. A shorter form of
    ;; processes:reattach calls the longer, which the advice reaches too.
    (let ([held? #f])
      (advice-add! processes:reattach
        (lambda (reattach . arguments)
          (unless held?
            (set! held? #t)
            (suspend (lambda (resume) (putprop 'terminal-test 'release resume))))
          (apply reattach arguments))))))

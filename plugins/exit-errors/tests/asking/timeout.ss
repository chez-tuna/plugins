(import (tuna) (minibuffer) (exit-errors) (exit-errors-test log))

(on-exit (lambda () (exit-errors-test/log:note! "configuration exiting")))

(dynamic-wind void (lambda () (exit)) (lambda () (car '())))
(exit-errors-test/log:note! "never")

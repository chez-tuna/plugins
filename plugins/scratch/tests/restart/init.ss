(import (tuna))

;; Reports are kept as data, so a test reads what was reported at start
;; and standard error stays empty.
(advice-add! report
  (lambda (next c) (putprop 'scratch-test 'reports (append (getprop 'scratch-test 'reports '()) (list c)))))

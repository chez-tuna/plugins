(import (tuna) (processes))

;; The spawn searches every folder of the PATH it is given before it finds
;; the program missing, which takes seconds for this many.
(define path
  (call-with-string-output-port
    (lambda (p) (do ([i 0 (+ i 1)]) ((= i 10000000)) (put-string p "/n:")))))

(processes:start-for-user "absent" '() (processes:options [environment (list (cons "PATH" path))]))
(exit)

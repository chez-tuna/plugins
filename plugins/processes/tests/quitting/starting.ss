(import (tuna) (processes) (processes-test family))

(define home (getenv "HOME"))

(do ([i 0 (+ i 1)]) ((= i 8))
  (processes:start-for-user "sh" (processes-test/family:staying (format "~a/user-~a" home i)))
  (processes:stop! (processes:start "sh" (processes-test/family:staying (format "~a/own-~a" home i)) (lambda (bytes end) (void)))))
(exit)

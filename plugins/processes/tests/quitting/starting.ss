(import (tuna) (processes) (processes-test family))

(define home (getenv "HOME"))

(do ([i 0 (+ i 1)]) ((= i 8))
  (processes:start "sh" (processes-test/family:staying (format "~a/running-~a" home i)) (lambda (bytes end) (void)))
  (processes:stop! (processes:start "sh" (processes-test/family:staying (format "~a/stopped-~a" home i)) (lambda (bytes end) (void)))))
(exit)

(import (tuna) (timers) (processes) (processes-test family) (processes-test quitting))

(define (file name) (string-append (getenv "HOME") "/" name))

(processes:start "sh" (processes-test/family:staying (file "before")) (lambda (bytes end) (void)))

(let ([leader (car (processes-test/family:wait-for-pids (file "before")))])
  (let wait ([tries 3000])
    (unless (or (memv leader (eval-in-module '(running:watched-groups) '(processes))) (zero? tries))
      (timers:sleep 0.01)
      (wait (- tries 1)))))

(processes-test/quitting:kill-watcher!)

(processes:start "sh" (processes-test/family:staying (file "after")) (lambda (bytes end) (void)))

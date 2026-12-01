(import (tuna) (timers) (processes) (processes-test family) (processes-test quitting)
        (only (processes running) watched-groups))

(define (file name) (string-append (getenv "HOME") "/" name))

(processes:start-for-user "sh" (processes-test/family:staying (file "before")))

(let ([leader (car (processes-test/family:wait-for-pids (file "before")))])
  (let wait ([tries 3000])
    (unless (or (memv leader (watched-groups)) (zero? tries))
      (timers:sleep 0.01)
      (wait (- tries 1)))))

(processes-test/quitting:kill-watcher!)

(processes:start-for-user "sh" (processes-test/family:staying (file "after")))

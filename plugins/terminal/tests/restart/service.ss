(import (tuna) (test-runner) (timers) (buffers) (processes) (terminal) (terminal-test))

(define (note! entry) (call-with-output-file "service-notes" (lambda (p) (write entry p) (newline p)) 'append))

(cond
  [(file-exists? "service-notes")
   (test-runner:wait-until (lambda () (buffers:find "*terminal*")))
   (let ([t (buffers:find "*terminal*")])
     (terminal:send! t "echo again\r")
     (terminal-test:wait-for t "\nagain\n$ ")
     (note! (list 'reattached (processes:pid (terminal:process t)))))]
  [else
   (let ([t (terminal:start #f)])
     (terminal-test:wait-for t "$ ")
     (note! (list 'started (processes:pid (terminal:process t)))))])
(timers:sleep 600)

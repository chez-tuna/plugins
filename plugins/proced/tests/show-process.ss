(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (processes) (buffers)
        (document) (views) (layout) (options) (echo-area) (minibuffer) (completion) (command-picker) (commands))

(define a (proced-test:start-sleep!))
(define b (proced-test:start-sleep!))

(proced-test:only-ours!)

(define (pid-at-point)
  (let ([doc (buffers:document (proced-test:buffer))])
    (let ([row (proced-test:row-at-line (document:line doc (views:point (proced-test:view))))])
      (and row (system-processes:row-pid row)))))

(test "proced:show-process reads a pid outside a list, shows *Proced* and puts point on its row's Args cell"
  (test-user:show! "|notes")
  (test-user:press! "M-x")
  (test-user:type! "proced:show-process")
  (test-user:press! "RET")
  (test-user:type! (number->string (processes:pid b)))
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (and (proced-test:buffer) (eqv? (processes:pid b) (pid-at-point)))))
  (check (eq? (proced-test:buffer) (views:buffer (layout:selected-view))))
  (let ([line (proced-test:line-of-pid (processes:pid b))])
    (check-equal? (proced-test:cell-position line 'proced:args) (views:point (proced-test:view)))))

(test "a filter, refinement or omission that hides the process is dropped"
  (proced-test:set-local! proced:filter (lambda (row) (eqv? (processes:pid a) (system-processes:row-pid row))))
  (proced-test:press-and-wait! "g")
  (check-equal? (list (processes:pid a)) (proced-test:pids))
  (views:with-view (proced-test:view) (commands:run proced:show-process (processes:pid b)))
  (test-runner:wait-until (lambda () (eqv? (processes:pid b) (pid-at-point))))
  (check-equal? #f (buffers:with-buffer (proced-test:buffer) (proced:filter))))

(test "run in a list, it shows the row at point's process"
  (views:set-point! (proced-test:view) (proced-test:cell-position (proced-test:line-of-pid (processes:pid a)) 'proced:pid))
  (test-user:press! "M-x")
  (test-user:type! "proced:show-process")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (eqv? (processes:pid a) (pid-at-point))))
  (check-equal? (proced-test:cell-position (proced-test:line-of-pid (processes:pid a)) 'proced:args)
                (views:point (proced-test:view))))

(test "a pid that is not one raises"
  (check-raises assertion-violation? (proced:show-process 0)))

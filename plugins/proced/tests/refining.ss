(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (processes)
        (buffers) (document) (views) (layout) (modes) (options) (echo-area) (minibuffer) (completion)
        (command-picker))

(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 3)))

(proced-test:only-ours!)

(options:set! proced:auto-update? #f proced:sort (list proced:pid) proced:descending? #f)

(proced-test:open!)
(proced-test:wait-for-rows 3)

(define (local option) (buffers:with-buffer (proced-test:buffer) (option)))

(define (point-at! line name)
  (views:set-point! (proced-test:view) (proced-test:cell-position line name))
  (test-user:settle))

(test "f reads a filter with completion over proced:filters; a label sets it, the lighter names it"
  (test-user:press! "f")
  (test-user:type! "tuna")
  (test-user:press! "RET")
  (check-equal? proced:tuna-process? (local proced:filter))
  (check (memv (get-process-id) (proced-test:pids)))
  (check-equal? "Proced: tuna by +PID" (local modes:mode-name)))

(test "the same filter again changes nothing; an empty answer shows every process"
  (let ([rewrites (proced-test:rewrites)])
    (test-user:press! "f")
    (test-user:type! "tuna")
    (test-user:press! "RET")
    (check-equal? rewrites (proced-test:rewrites)))
  (test-user:press! "f")
  (test-user:press! "M-RET")
  (check (> (length (proced-test:pids)) 10))
  (check-equal? #f (local proced:filter))
  (check-equal? "Proced by +PID" (local modes:mode-name))
  (test-user:press! "f")
  (test-user:type! "ours")
  (test-user:press! "RET"))

(define (formatted-reports thunk)
  (map (lambda (c)
         (if (format-condition? c)
             (apply format (condition-message c) (condition-irritants c))
             (condition-message c)))
       (test-runner:reports-during thunk)))

(test "a filter, sort attribute or format no entry names is refused with its name in the message"
  (check-equal? '("No filter named nosuch")
    (formatted-reports (lambda () (test-user:press! "f") (test-user:type! "nosuch") (test-user:press! "M-RET"))))
  (check-equal? '("No attribute named nosuch")
    (formatted-reports (lambda () (test-user:press! "s S") (test-user:type! "nosuch") (test-user:press! "M-RET"))))
  (check-raises (lambda (c) (equal? "No format named nosuch" (apply format (condition-message c) (condition-irritants c))))
    (views:with-view (proced-test:view) (proced:choose-format "nosuch"))))

(test "the tuna filter keeps Tuna's process, the processes it started, held ones included, which start outside Tuna's tree"
  (let ([held (processes:start "sleep" '("600") proced-test:ignore-output (lambda (status) (void))
                               (processes:options [held (processes:held-mode drop)]))])
    (test-runner:wait-until (lambda () (processes:pid held)))
    (proced-test:press-and-wait! "g")
    (let ([row (system-processes:row (processes:pid held))])
      (check (not (= (get-process-id) (system-processes:row-ppid row))))
      (check (proced:tuna-process? row))
      (check (proced:tuna-process? (system-processes:row (get-process-id))))
      (check (not (proced:tuna-process? (system-processes:row 1)))))
    (processes:stop! held)))

(test "RET on a cell narrows to rows whose value compares with it as the attribute's refinement says; refinements stack"
  (let ([first (car (proced-test:pids))])
    (point-at! 1 'proced:pid)
    (test-user:press! "RET")
    (check-equal? (list first) (proced-test:pids))
    (proced-test:press-and-wait! "g")
    (check-equal? 3 (length (proced-test:pids)))
    (point-at! 1 'proced:user)
    (test-user:press! "RET")
    (check-equal? 3 (length (proced-test:pids)))
    (point-at! 2 'proced:pid)
    (test-user:press! "RET")
    (check-equal? 1 (length (proced-test:pids)))))

(test "g drops the refinements, takes the next reading at once, and says nothing"
  (echo-area:message! "")
  (proced-test:press-and-wait! "g")
  (check-equal? 3 (length (proced-test:pids)))
  (check-equal? "" (or (proced-test:message) "")))

(test "RET off every cell, as on the mark column, or on a cell whose attribute has no refinement, says No refiner defined here."
  (views:set-point! (proced-test:view) (proced-test:line-start 1))
  (test-user:press! "RET")
  (check-equal? "No refiner defined here." (proced-test:message))
  (test-user:press! "T")
  (let ([line (proced-test:line-of-pid (car (proced-test:pids)))])
    (point-at! line 'proced:tree)
    (echo-area:message! "")
    (test-user:press! "RET")
    (check-equal? "No refiner defined here." (proced-test:message)))
  (test-user:press! "T"))

(test "<mouse-2> on a cell moves point there, then refines"
  (let* ([second (cadr (proced-test:pids))] [p (proced-test:cell-position 2 'proced:pid)])
    (test-user:click! (proced-test:view) p "<mouse-2>")
    (check-equal? (list second) (proced-test:pids))
    (check-equal? 1 (car (proced-test:point-line-column)))
    (proced-test:press-and-wait! "g")))

(test "a refinable cell's title is Emacs's help text; the pid's names its children"
  (check-equal? "mouse-2, RET: refine by attribute User -+-" (proced-test:cell-title 1 'proced:user))
  (check-equal? "mouse-2, RET: refine by attribute %Mem -++" (proced-test:cell-title 1 'proced:memory))
  (check-equal? "mouse-2, RET: refine by attribute Start ++-" (proced-test:cell-title 1 'proced:start))
  (check-equal? "mouse-2, RET: refine to process children" (proced-test:cell-title 1 'proced:pid)))

(test "the Buffer column names the buffer of the Tuna process a row is or descends from, Tuna for Tuna's others, nothing otherwise"
  (let* ([b (buffers:make "*sleeper*" "")] [p (proced-test:start-sleep!)])
    (processes:set-buffer! p b)
    (test-user:press! "F")
    (test-user:type! "medium")
    (test-user:press! "RET")
    (test-user:press! "f")
    (test-user:type! "tuna")
    (test-user:press! "RET")
    (proced-test:press-and-wait! "g")
    (check-equal? "*sleeper*" (proced-test:cell-text (proced-test:line-of-pid (processes:pid p)) 'proced:buffer))
    (check-equal? "Tuna" (proced-test:cell-text (proced-test:line-of-pid (get-process-id)) 'proced:buffer))
    (test-user:press! "f")
    (test-user:press! "M-RET")
    (check-equal? #f (proced-test:cell-text (proced-test:line-of-pid 1) 'proced:buffer))
    (processes:stop! p)))

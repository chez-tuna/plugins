(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (views) (buffers) (options)
        (layout-test parts))

(define name-of layout-test/parts:name-of)

(options:set! layout:display-action layout-split:display-below)

(define (fresh name) (buffers:make (buffers:free-name name) ""))

(define (start!)
  (let ([v (views:make (fresh "notes"))])
    (layout-test/parts:set-parts! (layout-test/parts:atom v))
    (layout:select! v)
    v))

(define (shown) (map name-of (layout:views)))

;; The thunk pauses as a question does, until the test resumes it with
;; a thunk whose values it returns.
(define resumer #f)

(define (asking)
  (suspend (lambda (resume) (set! resumer resume))))

(define (answer! thunk)
  (let ([resume resumer])
    (set! resumer #f)
    (resume thunk)
    (test-user:settle)))

(test "the buffer shows while the thunk waits, through a pause, and goes after its answer, the view selected before selected again"
  (let* ([v (start!)] [targets (fresh "targets")] [result #f]
         [t (spawn-task (lambda (restore) (set! result (layout:show-while targets asking))))])
    (test-user:settle)
    (check-equal? (list (name-of v) (buffers:name targets)) (shown))
    (check (eq? v (layout:selected-view)))
    (answer! (lambda () 'answered))
    (check-equal? 'answered result)
    (check-equal? (list (name-of v)) (shown))
    (check (eq? v (layout:selected-view)))
    (check (buffers:live? targets))))

(test "a raise from the thunk takes the display away and reaches the caller"
  (let* ([v (start!)] [targets (fresh "targets")] [caught #f]
         [t (spawn-task (lambda (restore)
                          (guard (c [(error? c) (set! caught (condition-message c))])
                            (layout:show-while targets asking))))])
    (test-user:settle)
    (check-equal? (list (name-of v) (buffers:name targets)) (shown))
    (answer! (lambda () (error 'asking "cancelled")))
    (check-equal? "cancelled" caught)
    (check-equal? (list (name-of v)) (shown))
    (check (eq? v (layout:selected-view)))))

(test "a stop of the task while the thunk waits takes the display away, which no handler sees"
  (let* ([v (start!)] [targets (fresh "targets")]
         [t (spawn-task (lambda (restore) (layout:show-while targets asking)))])
    (test-user:settle)
    (check-equal? (list (name-of v) (buffers:name targets)) (shown))
    (set! resumer #f)
    (stop-task t)
    (test-user:settle)
    (check-equal? (list (name-of v)) (shown))
    (check (eq? v (layout:selected-view)))))

(test "a view the user turned to another buffer meanwhile is left as it is"
  (let* ([v (start!)] [targets (fresh "targets")] [other (fresh "other")]
         [t (spawn-task (lambda (restore) (layout:show-while targets asking)))])
    (test-user:settle)
    (let ([shown-in (find (lambda (w) (eq? (views:buffer w) targets)) (layout:views))])
      (views:set-buffer! shown-in other)
      (answer! (lambda () #t))
      (check-equal? (list (name-of v) (buffers:name other)) (shown)))))

(test "show-while checks its buffer and its thunk"
  (check-raises assertion-violation? (layout:show-while "targets" asking))
  (check-raises assertion-violation? (layout:show-while (fresh "targets") 'asking)))

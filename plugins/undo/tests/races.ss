(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (commands) (buffers) (undo) (undo-test edits)
        (rename (only (chezscheme) sleep) (sleep chez:sleep)))

(define (states b) (map (lambda (s) (list (car s) (cadr s))) (cddr (undo:history b))))

;; While the main thread itself waits busily, it keeps its own deadline.
(define (spin-until done?)
  (let ([deadline (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 30))])
    (let loop ()
      (unless (done?)
        (when (time>? (current-time 'time-monotonic) deadline)
          (errorf 'spin-until "~s did not hold within 30 s" done?))
        (loop)))))

;; A quit landing among a new buffer's after-edit entries before undo's
;; skips undo's record of its first edit, "a".
(define (skip-first-record! name)
  (let ([f (buffers:make name "\n")])
    (define (quit-at-first b e) (when (eq? b f) (raise (make-cancelled 'quit))))
    (hooks:add! buffers:after-edit quit-at-first -1)
    (check-raises cancelled? (buffers:replace! f 1 1 "a"))
    (hooks:remove! buffers:after-edit quit-at-first)
    f))

(test "a quit that lands before undo records a new buffer's first edit leaves that edit in the history"
  (let ([f (skip-first-record! "first")])
    (buffers:replace! f 2 2 "b")
    (undo:go-to! f 0)
    (check-equal? "\n" (undo-test/edits:text f))))

(test "an undo straight after a quit that skipped the record of a new buffer's first edit takes that edit back"
  (let ([f (skip-first-record! "first-undone")])
    (undo:go-to! f 0)
    (check-equal? "\n" (undo-test/edits:text f))))

(test "a skipped first record the buffer no longer keeps is warned of when the history starts, though silent edits came after"
  (let ([f (skip-first-record! "first-dropped")])
    (do ([i 0 (+ i 1)]) ((= i 1100)) (buffers:with-silent-edits f (buffers:replace! f 1 1 "x")))
    ;; A buffer drops its oldest edits once the user has been idle a
    ;; second, and only a key starts an idle period.
    (test-user:press! "C-g")
    (test-runner:wait-until (lambda () (not (buffers:edits-since f 0))))
    (buffers:with-silent-edits f (buffers:replace! f 1 1 "x"))
    (check-equal? '((undo "edits were made that undo could not record, so the history of first-dropped starts again"))
      (undo-test/edits:reports-during (lambda () (undo:go-to! f 0))))))

(test "an edit made with no history kept, inside a silent edit's own, stays out of the next history"
  (let ([f (buffers:make "kept-out" "\n")] [made? #f])
    (define (edit-once b e)
      (when (and (eq? b f) (not made?))
        (set! made? #t)
        (buffers:set-silent! f #f)
        (buffers:replace! f 1 1 "b")))
    (buffers:with-buffer f (options:set-local! undo:limit 0))
    (hooks:add! buffers:after-edit edit-once -1)
    (buffers:set-silent! f #t)
    (buffers:replace! f 1 1 "s")
    (hooks:remove! buffers:after-edit edit-once)
    (buffers:with-buffer f (options:unset-local! undo:limit))
    (buffers:replace! f 1 1 "c")
    (check-equal? "cbs\n" (undo-test/edits:text f))
    (undo:go-to! f 0)
    (check-equal? "bs\n" (undo-test/edits:text f))))

(test "a silent edit made inside a new buffer's first edit, before undo records it, is carried past once"
  (let ([f (buffers:make "first-silent" "\n")] [echoed? #f])
    (define (echo b e)
      (when (and (eq? b f) (not echoed?))
        (set! echoed? #t)
        (buffers:with-silent-edits f (buffers:replace! f 2 2 "s"))))
    (hooks:add! buffers:after-edit echo -1)
    (buffers:replace! f 1 1 "a")
    (hooks:remove! buffers:after-edit echo)
    (check-equal? "as\n" (undo-test/edits:text f))
    (undo:go-to! f 0)
    (check-equal? "s\n" (undo-test/edits:text f))))

(test "a quit that lands in an edit group's body undoes the body's edits"
  (let* ([q (buffers:make "quit" "\n")]
         [body (spawn-task
                 (lambda (restore)
                   (undo:with-edit-group q
                     (buffers:replace! q 1 1 "q")
                     (cancel-task (current-task))
                     (let loop () (loop)))))])
    (check-equal? '()
      (undo-test/edits:reports-during (lambda () (check-raises cancelled? (test-runner:join body)))))
    (check-equal? '("\n" ((0 #f))) (list (undo-test/edits:text q) (states q)))))

(test "quits landing in typing, undo and redo, and in the hooks that record them, leave a tree that still matches the text"
  (let* ([storm (buffers:make "storm" "storm\n")]
         [quitting #t] [stopped #f] [quits 0] [rounds 0] [stressed (current-task)] [until (+ (real-time) 1500)]
         [refusals 0]
         [refused? (lambda (c)
                     (and (message-condition? c)
                          (member (condition-message c) '("no further undo information" "no further redo information"))))]
         [count-refusals (lambda (next c) (if (refused? c) (set! refusals (+ refusals 1)) (next c)))]
         ;; A quit ends a run unreported, with no values; so does a
         ;; refusal, which is reported.
         [run! (lambda (command . args)
                 (let ([refused refusals])
                   (when (and (null? (call-with-values (lambda () (apply undo-test/edits:run-in storm command args)) list))
                              (= refused refusals))
                     (set! quits (+ quits 1)))))])
    (advice-add! report count-refusals)
    ;; A user's quit cancels the main thread's running task from another
    ;; thread, landing up to a thousand calls after it is asked for, so the
    ;; one guard holds from before the first until after the last has
    ;; landed: a quit between two guards would end the test.
    (let again ()
      (guard (c [(cancelled? c) (set! quits (+ quits 1)) (again)])
        (when (= quits 0)
          (fork-task
            (lambda (restore)
              (let loop ()
                (if quitting
                    (begin
                      (cancel-task stressed)
                      (chez:sleep (make-time 'time-duration 1000000 0))
                      (loop))
                    (set! stopped #t))))))
        (let loop ()
          (when (< (real-time) until)
            (run! undo-test/edits:type "s")
            (run! undo-test/edits:insert 1 "i")
            (run! undo:undo 1)
            (run! undo:redo 1)
            (set! rounds (+ rounds 1))
            (loop)))
        (set! quitting #f)
        (spin-until (lambda () stopped))
        (let settle ([n 0]) (when (< n 100000) (settle (+ n 1))))))
    (advice-remove! report count-refusals)
    (check (> rounds 30))
    (check (> quits 30))
    (let ([final (list (undo-test/edits:text storm) (states storm) (car (undo:history storm)))])
      (undo:go-to! storm 0)
      (check-equal? "storm\n" (undo-test/edits:text storm))
      (undo:go-to! storm (caddr final))
      (check-equal? final (list (undo-test/edits:text storm) (states storm) (car (undo:history storm))))))
  (undo-test/edits:take-said!))

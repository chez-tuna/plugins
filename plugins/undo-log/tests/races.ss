(import (tuna) (test) (test-runner) (test-user) (options) (document) (buffers) (files) (undo) (undo-log) (undo-log-test edits) (undo-log-test logs)
        (rename (only (chezscheme) sleep) (sleep chez:sleep)))

(options:set! undo-log:keep-log? (lambda (path) #t))

(define (text b) (document:text (buffers:document b)))

(define (visited name text)
  (let ([path (undo-log-test/logs:home-path name)])
    (undo-log-test/logs:write-text! path text)
    (files:visit path)))

(define (edit-batches! b n s)
  (do ([i 0 (+ i 1)]) ((= i n))
    (buffers:replace! b 1 1 s)
    (test-user:settle)))

(define big (visited "big.txt" "big\n"))

(test "two visits of one file at once attach one history"
  (let ([twice (visited "twice.txt" "twice\n")])
    (undo-log-test/edits:run-in twice undo-log-test/edits:insert 1 "2")
    (undo-log-test/logs:logged-kinds (undo-log-test/logs:home-path "twice.txt") 4)
    (buffers:kill! twice))
  (let ([visits (map test-runner:join
                     (map (lambda (i) (spawn-task (lambda (restore) (files:visit (undo-log-test/logs:home-path "twice.txt"))))) '(1 2)))])
    (check-equal? (list #t "twice\n" '((0 #f) (1 0)))
      (list (eq? (car visits) (cadr visits)) (text (car visits)) (undo-log-test/edits:states (car visits))))
    (undo-log-test/edits:run-in (car visits) undo:redo 1)
    (check-equal? "2twice\n" (text (car visits)))))

;; While the main thread itself waits busily, it keeps its own deadline.
(define (spin-until done?)
  (let ([deadline (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 30))])
    (let loop ()
      (unless (done?)
        (when (time>? (current-time 'time-monotonic) deadline)
          (errorf 'spin-until "~s did not hold within 30 s" done?))
        (loop)))))

(test "quits landing in typing, undo and redo, in the hooks that record them and in the log's bookkeeping leave a tree that matches the text"
  (let* ([storm (visited "storm.txt" "storm\n")]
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
                   (when (and (null? (call-with-values (lambda () (apply undo-log-test/edits:run-in storm command args)) list))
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
            (run! undo-log-test/edits:type "s")
            (run! undo-log-test/edits:insert 1 "i")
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
    (let ([final (list (text storm) (undo-log-test/edits:states storm) (car (undo:history storm)))])
      (undo:go-to! storm 0)
      (check-equal? "storm\n" (text storm))
      (undo:go-to! storm (caddr final))
      (check-equal? final (list (text storm) (undo-log-test/edits:states storm) (car (undo:history storm)))))))

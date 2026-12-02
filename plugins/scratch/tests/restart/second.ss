(import (tuna) (test) (test-runner) (options) (ask) (commands) (buffers) (document) (views) (layout) (modes) (undo)
        (buffer-picker) (timers) (scratch) (scratch-test kept))

(define (settle) (test-runner:wait-for-batch) (test-runner:wait-for-batch))

(test-runner:wait-until (lambda () (buffers:find "*odd mode*")))

(define a (buffers:find "*scratch*"))
(define b (buffers:find "*notes draft*"))
(define c (buffers:find "*clean*"))
(define d (buffers:find "*odd mode*"))

(define (text x) (document:text (buffers:document x)))

(define (undo! x) (buffers:with-buffer x (commands:run undo:undo 1)))
(define (redo! x) (buffers:with-buffer x (commands:run undo:redo 1)))

(test "each scratch buffer comes back under its name, renamed or not, with its text, mode and modified flag, in its place in the order of use"
  (check (for-all scratch:scratch? (list a b c d)))
  (check-equal? '("*scratch*" "*notes draft*" "*clean*" "*odd mode*")
                (map buffers:name (filter scratch:scratch? (buffers:all))))
  (check-equal? (list "one two" #t 'modes:fundamental) (list (text a) (buffers:modified? a) (modes:major-mode a)))
  (check-equal? (list "draft text" #t 'modes:special) (list (text b) (buffers:modified? b) (modes:major-mode b)))
  (check-equal? (list "" #f) (list (text c) (buffers:modified? c))))

(test "the view shows the scratch buffer it showed, with its point"
  (test-runner:wait-until (lambda () (eq? a (views:buffer (layout:selected-view)))))
  (check-equal? 5 (views:point (layout:selected-view))))

(test "a kept mode that is no longer defined becomes scratch:mode, with a warning"
  (check-equal? 'modes:fundamental (modes:major-mode d))
  (check-equal? '("the mode ~a of a kept scratch buffer is not one it can be in, so it is in ~a")
                (map condition-message (filter warning? (getprop 'scratch-test 'reports '())))))

(test "undo and redo cross the restart; undo back to the text the buffer was made with marks it unmodified"
  (undo! a)
  (check-equal? '("one" #t) (list (text a) (buffers:modified? a)))
  (undo! a)
  (check-equal? '("" #f) (list (text a) (buffers:modified? a)))
  (redo! a)
  (redo! a)
  (check-equal? '("one two" #t) (list (text a) (buffers:modified? a))))

(test "after the restart, an edit undone back to the text last written leaves the buffer modified, so C-x k asks, and a refusal keeps it and its files"
  (buffers:replace! b 11 11 "!")
  (settle)
  (undo! b)
  (check-equal? '("draft text" #t) (list (text b) (buffers:modified? b)))
  (let ([asked '()])
    (options:with ([ask:multiple-choice-reader (lambda (question options) (set! asked (cons question asked)) 'no)])
      (commands:run buffer-picker:kill-buffer b))
    (check-equal? '("Buffer *notes draft* has unsaved text; kill anyway? ") asked)
    (check (buffers:live? b))
    (check-equal? 2 (length (scratch-test/kept:files-of (scratch-test/kept:id-of "*notes draft*"))))))

(test "a view whose buffer no plugin made again keeps waiting for it, even once Tuna has idled"
  (check (not (buffers:find "transient")))
  (let ([v (find (lambda (v) (not (views:buffer v))) (layout:views))])
    (check v)
    (timers:set-idle! #t)
    (timers:sleep 1.5)
    (check-equal? #f (views:buffer v))))

(import (tuna) (test) (test-runner) (test-user) (buffers) (views) (layout) (options) (keys) (ask) (command-picker) (next-error) (echo-area))

(define moves '())

(define (list-buffer! name)
  (let ([b (buffers:make name "")])
    (buffers:with-buffer b
      (options:set-local! next-error:function
        (lambda (view n from) (set! moves (cons (list (buffers:name (views:buffer view)) n from) moves)))))
    b))

(define (said keys)
  (test-runner:shown-reports-during (lambda () (test-user:press! keys))))

(define (take-moves!) (let ([m (reverse moves)]) (set! moves '()) m))

(define plain (buffers:make "plain" "text\n"))

(test "with no list, M-g n says no buffer has loci"
  (layout:switch-to-buffer plain)
  (check-equal? '((next-error:find-buffer "No buffers contain error message locations")) (said "M-g n")))

(define one (list-buffer! "*one*"))
(define two (list-buffer! "*two*"))

(test "with no list used yet, the current buffer is used when it is a list, else the first list among buffers:all"
  (layout:switch-to-buffer two)
  (test-user:press! "M-g n")
  (layout:switch-to-buffer plain)
  (test-user:press! "M-g p")
  (check-equal? '(("*two*" 1 point) ("*two*" -1 point)) (take-moves!))
  (check-equal? two (next-error:last-buffer))
  (check-equal? "Previous locus from *two*" (echo-area:current-message)))

(test "the last list used wins over the current buffer; C-u restarts, saying First; digits count"
  (next-error:select-buffer one)
  (layout:switch-to-buffer two)
  (test-user:press! "C-u M-g n")
  (check-equal? "First locus from *one*" (echo-area:current-message))
  (test-user:press! "M-3 M-g M-n")
  (test-user:press! "M-2 M-g M-p")
  (test-user:press! "C-x `")
  (check-equal? '(("*one*" 1 start) ("*one*" 3 point) ("*one*" -2 point) ("*one*" 1 point)) (take-moves!)))

(test "a killed last list is passed over; select-buffer refuses a buffer that is no list"
  (buffers:kill! one)
  (layout:switch-to-buffer plain)
  (test-user:press! "M-g n")
  (check-equal? '(("*two*" 1 point)) (take-moves!))
  (check-raises assertion-violation? (next-error:select-buffer plain)))

(test "the function gets a view showing the list, the selected one when it shows it, and the list is shown when no view does"
  (let ([seen #f])
    (buffers:with-buffer two
      (options:set-local! next-error:function (lambda (view n from) (set! seen view))))
    (layout:switch-to-buffer plain)
    (test-user:press! "M-g n")
    (check (views:view? seen))
    (check-equal? two (views:buffer seen))
    (check (memq seen (layout:views)))
    (layout:select! seen)
    (test-user:press! "M-g n")
    (check-equal? seen (layout:selected-view))
    (buffers:with-buffer two
      (options:set-local! next-error:function
        (lambda (view n from) (set! moves (cons (list (buffers:name (views:buffer view)) n from) moves)))))))

(test "M-0 M-g n says Current; next-error:first-error counts from the start"
  (test-user:press! "M-0 M-g n")
  (check-equal? "Current locus from *two*" (echo-area:current-message))
  (test-user:press! "M-x")
  (test-user:type! "next-error:first-error")
  (test-user:press! "RET")
  (check-equal? '(("*two*" 0 point) ("*two*" 1 start)) (take-moves!))
  (check-equal? "First locus from *two*" (echo-area:current-message)))

(test "asked, select-buffer offers the live lists and makes the one chosen the last list"
  (let ([three (list-buffer! "*three*")] [offered #f])
    (options:set! ask:choice-reader
      (lambda (question choices) (set! offered (map car choices)) (cdr (assoc "*three*" choices))))
    (test-user:press! "M-x")
    (test-user:type! "next-error:select-buffer")
    (test-user:press! "RET")
    (options:unset! ask:choice-reader)
    (check-equal? '("*three*" "*two*") (list-sort string<? offered))
    (check-equal? three (next-error:last-buffer))))

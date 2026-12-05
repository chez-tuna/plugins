(import (tuna) (test) (test-runner) (test-user) (options) (hooks) (buffers) (document) (terminal) (terminal-test)
        (only (chezscheme) bytes-allocated))

(define (text-lines t) (terminal-test:lines (terminal-test:text t)))

(test "a program that floods output loses no row, and the scrollback keeps terminal:scrollback-lines lines"
  (let ([t (terminal-test:shell!)])
    (terminal:send! t "seq 1 300000; echo done\r")
    (terminal-test:wait-for t "\n300000\ndone\n$ ")
    (let* ([all (text-lines t)] [numbers (map string->number (list-head all 10021))])
      (check-equal? 10024 (length all))
      (check-equal? '(289979 299999) (list (car numbers) (list-ref numbers 10020)))
      (check (let loop ([ns numbers]) (or (null? (cdr ns)) (and (= (+ (car ns) 1) (cadr ns)) (loop (cdr ns)))))))
    (terminal-test:show! t)
    (terminal:send! t "yes flood\r")
    (terminal-test:wait-for t "flood\nflood\nflood\n")
    (test-user:press! "C-c C-c")
    (test-runner:wait-until (lambda () (equal? "$ " (car (reverse (terminal-test:screen-lines t))))))
    (check-equal? 10024 (length (text-lines t)))
    (terminal:send! t "printf 'w%.0s' $(seq 1 200); echo; seq 1 30\r")
    (terminal-test:wait-for t "\n30\n$ ")
    (check-equal? '(200)
                  (map string-length (filter (lambda (l) (and (> (string-length l) 0) (char=? (string-ref l 0) #\w))) (text-lines t))))
    (buffers:kill! t)))

(test "a change of scrollback-lines trims the scrollback of running terminals at once"
  (let ([t (terminal-test:shell!)])
    (terminal:send! t "seq 1 500\r")
    (terminal-test:wait-for t "\n500\n$ ")
    (check-equal? 502 (length (text-lines t)))
    (options:set! terminal:scrollback-lines 100)
    (check-equal? '(124 "378") (let ([ls (text-lines t)]) (list (length ls) (car ls))))
    (terminal:send! t "seq 501 700\r")
    (terminal-test:wait-for t "\n700\n$ ")
    ;; With its own limit at 100 lines, libghostty may prune rows of a
    ;; burst before the plugin copies them, which leaves a line saying so,
    ;; so only the count and the newest rows are certain.
    (let ([ls (text-lines t)])
      (check-equal? 124 (length ls))
      (check-equal? (append (map (lambda (i) (number->string (+ 677 i))) (iota 24)) '("$ "))
                    (list-tail ls 99)))
    (buffers:kill! t)))

;; The line goes before the rows copied after it, at least as many as the
;; scrollback keeps, so the buffer's limit trims it in the same write.
(test "rows that libghostty pruned before the plugin copied them leave a line in the scrollback"
  (let ([t (terminal-test:shell!)] [written '()])
    (hooks:add! buffers:after-edit
      (lambda (b e)
        (when (eq? b t)
          (set! written (cons (document:text (buffers:piece-document (buffers:edit-inserted e))) written)))))
    (terminal:send! t "yes '' | head -n 6000; echo after\r")
    (terminal-test:wait-for t "\nafter\n$ ")
    (check (exists (lambda (w) (terminal-test:index-of w "[Output was lost here.]")) written))))

(test "a terminal fed output for a long run keeps its edit log within buffers:log-limit"
  (let ([t (terminal-test:shell!)] [retained (lambda () (test-runner:collect-garbage) (bytes-allocated))])
    (define (run! n)
      ;; A pause after every fourth line keeps the output in many small
      ;; writes. bash's own read waits it out on the terminal, where nothing
      ;; is typed, since starting a sleep program for each took half a
      ;; minute on a Mac runner.
      (terminal:send! t (format "for i in $(seq 1 4000); do echo line $i of run ~a; [ $((i % 4)) = 0 ] && read -t 0.0001; done; echo done-~a\r" n n))
      (terminal-test:wait-for t (format "\ndone-~a\n$ " n)))
    (run! 1)
    (run! 2)
    (let ([base (retained)])
      (run! 3)
      (run! 4)
      (run! 5)
      (check (< (- (retained) base) (* 2 1024 1024))))
    (buffers:kill! t)))

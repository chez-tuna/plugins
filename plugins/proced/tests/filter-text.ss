(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (processes)
        (buffers) (document) (views) (layout) (modes) (options) (echo-area) (minibuffer) (completion) (command-picker)
        (header-line) (keys))

(define (holds? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(define (ignore-output bytes end) (void))

(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 3)))

(define other-sleep
  (let ([p (processes:start "sleep" '("601") ignore-output)])
    (test-runner:wait-until (lambda () (processes:pid p)))
    p))

(define (ours-or-other? row)
  (and (memv (system-processes:row-pid row) (cons (processes:pid other-sleep) (proced-test:ours))) #t))

(options:set! proced:filters (cons (cons "ours" ours-or-other?) (proced:filters)))
(options:set! proced:filter ours-or-other?)

(proced-test:open!)
(proced-test:wait-for-rows 4)

(test "/ reads text and keeps the rows whose command line holds it, ignoring case; the header shows it"
  (test-user:press! "/")
  (test-user:type! "SLEEP 601")
  (test-user:press! "RET")
  (proced-test:wait-for-rows 1)
  (check-equal? (list (processes:pid other-sleep)) (proced-test:pids))
  (check (holds? (proced-test:header-text) "/ SLEEP 601")))

(test "the text filter holds across readings"
  (proced-test:wait-for-reading)
  (proced-test:wait-for-reading)
  (check-equal? (list (processes:pid other-sleep)) (proced-test:pids)))

(test "an empty answer clears it"
  (test-user:press! "/")
  (test-user:press! "RET")
  (proced-test:wait-for-rows 4)
  (check (not (holds? (proced-test:header-text) "/ "))))

(test "<f4> is / too"
  (check (eq? proced:filter-text (keys:lookup-in (list proced:keymap) "<f4>"))))

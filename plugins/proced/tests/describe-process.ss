(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (processes) (metrics)
        (buffers) (document) (views) (layout) (modes) (options) (keys) (charts) (echo-area) (minibuffer) (completion)
        (command-picker) (only (procfs) make-procfs procfs-process-stat))

(define (ignore-output bytes end) (void))

(define a (proced-test:start-sleep!))
(define child (proced-test:start-sleep!))

(proced-test:only-ours!)

(options:set! proced:sort (list proced:pid) proced:descending? #f proced:interval 0.5)

(proced-test:open!)
(proced-test:wait-for-rows 2)

(define list-buffer (proced-test:buffer))

(define (process-buffer pid) (buffers:find (format "*Process: ~a*" pid)))

(define (goto-pid! pid)
  (views:set-point! (proced-test:view) (proced-test:cell-position (proced-test:line-of-pid pid) 'proced:args))
  (test-user:settle))

(define (text-of b)
  (let ([doc (buffers:document b)]) (buffers:text-between doc 0 (document:length doc))))

(define (holds? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(define (figure label)
  (test-user:settle)
  (let ([entries (test-user:elements (test-user:screen) "proced-process-entry")])
    (let ([e (find (lambda (e) (equal? label (test-user:element-text (car (test-user:elements e "proced-process-label"))))) entries)])
      (and e (test-user:element-text (car (test-user:elements e "proced-process-value")))))))

(define (labels-of pid) (let ([r (system-processes:row pid)]) (list pid (system-processes:row-boot-start r))))

(test "i off every row says No process at point"
  (views:set-point! (proced-test:view) (- (document:length (buffers:document list-buffer)) 1))
  (check-equal? '("No process at point")
    (map condition-message (test-runner:reports-during (lambda () (test-user:press! "i"))))))

(test "i shows *Process: PID* for the row at point, selected, in proced:process-mode, and watches the process"
  (goto-pid! (processes:pid a))
  (test-user:press! "i")
  (let ([b (process-buffer (processes:pid a))])
    (check b)
    (check (eq? b (views:buffer (layout:selected-view))))
    (check (eq? proced:process-mode (modes:major-mode b)))
    (check (buffers:read-only? b))
    (check (holds? (text-of b) "sleep 600"))
    (test-runner:wait-until (lambda () (pair? (metrics:points system-processes:rss (labels-of (processes:pid a))))))
    (test-runner:wait-until (lambda () (figure "State")))
    (check-equal? "S" (figure "State"))))

(test "the buffer draws three charts of the group process, and a reading edits nothing"
  (let ([b (process-buffer (processes:pid a))])
    (check-equal? 3 (length (test-user:elements (test-user:screen) "charts-atom")))
    (let ([version (buffers:version b)])
      (proced-test:wait-for-reading)
      (proced-test:wait-for-reading)
      (check-equal? version (buffers:version b)))))

(test "i again on the same pid shows the same buffer"
  (layout:select! (find (lambda (v) (eq? (views:buffer v) list-buffer)) (layout:views)))
  (goto-pid! (processes:pid a))
  (test-user:press! "i")
  (check-equal? 1 (length (filter (lambda (b) (holds? (buffers:name b) "*Process: ")) (buffers:all)))))

(test "k in the buffer signals its process, and the buffer then says it ended"
  (let ([b (process-buffer (processes:pid a))] [pid (processes:pid a)])
    (layout:select! (find (lambda (v) (eq? (views:buffer v) b)) (layout:views)))
    (test-user:press! "k")
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () (processes:status a)))
    (test-runner:wait-until (lambda () (let ([s (figure "State")]) (and s (holds? s "Ended")))))
    (check-equal? "Process: sleep (ended)" (buffers:with-buffer b (modes:mode-name)))
    (check (holds? (test-user:element-text (car (test-user:elements (test-user:screen) "echo-area-message"))) ""))))

(test "proced:marked-rows of a process buffer is its process's last row, ended or not"
  (let ([rows (proced:marked-rows (process-buffer (processes:pid a)))])
    (check-equal? (list (processes:pid a)) (map system-processes:row-pid rows))))

(test "killing the buffer withdraws its watch"
  (let* ([pid (processes:pid child)] [b #f])
    (layout:select! (find (lambda (v) (eq? (views:buffer v) list-buffer)) (layout:views)))
    (goto-pid! pid)
    (test-user:press! "i")
    (set! b (process-buffer pid))
    (test-runner:wait-until (lambda () (pair? (metrics:points system-processes:rss (labels-of pid)))))
    (buffers:kill! b)
    (test-user:settle)
    (let ([count (length (metrics:points system-processes:rss (labels-of pid)))])
      (proced-test:wait-for-reading)
      (proced-test:wait-for-reading)
      (check-equal? count (length (metrics:points system-processes:rss (labels-of pid)))))))

(test "M-x proced:describe-process outside a list reads a pid; a pid no reading has raises No process PID"
  (test-user:show! "|notes")
  (test-user:press! "M-x")
  (test-user:type! "proced:describe-process")
  (test-user:press! "RET")
  (test-user:type! (number->string (processes:pid child)))
  (test-user:press! "RET")
  (check (process-buffer (processes:pid child)))
  (check-equal? '("No process 999999999")
    (map (lambda (c) (apply format (condition-message c) (condition-irritants c)))
         (test-runner:reports-during (lambda () (commands:run proced:describe-process 999999999))))))

(test "a double click on a row describes its process, as i does"
  (check (eq? proced:describe-process (keys:lookup-in (list proced:keymap) "<double-mouse-1>")))
  (check (eq? proced:describe-process (keys:lookup-in (list proced:keymap) "i"))))

(test "the keys of a process buffer: k x signal, r renice, ^ the list, + - = zoom its charts"
  (check-equal? (list proced:send-signal proced:send-signal proced:renice proced:show-process charts:zoom-in charts:zoom-out
                      charts:reset-window)
    (map (lambda (k) (keys:lookup-in (list proced:process-keymap) k)) '("k" "x" "r" "^" "+" "-" "="))))

(test "the Buffer column names a process's starter when it has no live buffer, and Tuna for one a command started"
  (let ([lsp (call-as-owner '(lsp) (lambda () (processes:start "sleep" '("602") ignore-output)))]
        [command (call-as-owner '(repl) (lambda () (processes:start "sleep" '("603") ignore-output)))])
    (test-runner:wait-until (lambda () (and (processes:pid lsp) (processes:pid command))))
    (layout:select! (layout:display-buffer list-buffer))
    (proced-test:set-local! proced:filter
      (lambda (row) (and (memv (system-processes:row-pid row) (list (processes:pid lsp) (processes:pid command))) #t)))
    (proced-test:set-local! proced:format (list proced:pid proced:buffer proced:args))
    (proced-test:press-and-wait! "g")
    (proced-test:wait-for-rows 2)
    (check-equal? "lsp" (proced-test:cell-text (proced-test:line-of-pid (processes:pid lsp)) 'proced:buffer))
    (check-equal? "Tuna" (proced-test:cell-text (proced-test:line-of-pid (processes:pid command)) 'proced:buffer))
    (processes:stop! lsp)
    (processes:stop! command)))

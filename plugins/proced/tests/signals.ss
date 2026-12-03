(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (processes)
        (buffers) (document) (views) (layout) (layout-split) (modes) (options) (hooks) (echo-area) (minibuffer)
        (completion) (command-picker) (header-line) (help) (completion-test sessions) (sampler-test) (only (procfs) make-procfs procfs-process-stat))

(define (ignore-status status) (void))

(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 3)))

(proced-test:only-ours!)

(options:set! proced:sort (list proced:pid) proced:descending? #f proced:auto-update? #f)

(proced-test:open!)
(proced-test:wait-for-rows 3)

(define signalled 0)

(define (note-signal) (set! signalled (+ signalled 1)))

(hooks:add! proced:after-signal note-signal)

(define (marked-buffer)
  (let ([b (buffers:find " *Marked Processes*")])
    (and b (exists (lambda (v) (eq? (views:buffer v) b)) (layout:views)) b)))

(define (question)
  (let ([p (minibuffer:current-prompt)]) (and p (minibuffer:prompt-question p))))

(define (alive? p) (and (procfs-process-stat (make-procfs) (processes:pid p)) #t))

(define (goto-line! line)
  (views:set-point! (proced-test:view) (proced-test:cell-position line 'proced:args))
  (test-user:settle))

(define (view-count) (length (layout:views)))

(define (header-line-element v)
  (test-user:settle)
  (let ([at (number->string (document:node-start (layout:view-node v)))])
    (car (test-user:elements
           (find (lambda (e) (equal? at (test-user:element-attribute e "data-at")))
                 (test-user:elements (test-user:screen) "layout-view"))
           "header-line"))))

(define (header-line-text-in v) (test-user:element-text (header-line-element v)))


(test "k on an empty line, with no row marked, says No process at point and reads nothing"
  (views:set-point! (proced-test:view) (- (document:length (buffers:document (proced-test:buffer))) 1))
  (check-equal? '("proced:send-signal: No process at point")
    (map (lambda (c) (format "~a: ~a" (condition-who c) (condition-message c)))
         (test-runner:reports-during (lambda () (test-user:press! "k")))))
  (check-equal? #f (question))
  (check-equal? '("proced:renice: No process at point")
    (map (lambda (c) (format "~a: ~a" (condition-who c) (condition-message c)))
         (test-runner:reports-during (lambda () (test-user:press! "r"))))))

(test "k shows the marked rows' lines in *Marked Processes*, with the column names plain in its header line, and asks for a signal"
  (let ([views (view-count)] [selected (layout:selected-view)])
    (goto-line! 1)
    (test-user:press! "C-u 2 m")
    (test-user:press! "k")
    (check-equal? "Send signal [2 processes] (default TERM): " (question))
    (let ([b (marked-buffer)])
      (check b)
      (check-equal? (map (lambda (line) (string-append "  " (substring line 2 (string-length line))))
                         (list-head (proced-test:lines) 2))
                    (let ([doc (buffers:document b)])
                      (let loop ([cs (string->list (buffers:text-between doc 0 (document:length doc)))] [line '()] [acc '()])
                        (cond
                          [(null? cs) (reverse (cons (list->string (reverse line)) acc))]
                          [(char=? (car cs) #\newline) (loop (cdr cs) '() (cons (list->string (reverse line)) acc))]
                          [else (loop (cdr cs) (cons (car cs) line) acc)]))))
      (check-equal? #f (buffers:with-buffer b (views:wrap-lines)))
      (let ([v (find (lambda (v) (eq? (views:buffer v) b)) (layout:views))])
        (check-equal? (proced-test:header-text) (header-line-text-in v))
        (check-equal? '() (test-user:elements-with (header-line-element v) "data-part"))))
    (let ([s (completion-test/sessions:session)])
      (check (member "TERM" (completion-test/sessions:texts s))))
    (test-user:press! "C-g")
    (check-equal? #f (marked-buffer))
    (check-equal? views (view-count))
    (check (eq? selected (layout:selected-view)))
    (check (for-all alive? sleeps))
    (check-equal? 0 signalled)))

(define (process-of pid) (find (lambda (p) (eqv? pid (processes:pid p))) sleeps))

(test "RET on an empty input answers the default, TERM, sent to each marked row; it says so, runs proced:after-signal and takes the next reading; the display goes"
  (let ([targets (map process-of (map system-processes:row-pid (proced:marked-rows (proced-test:buffer))))]
        [rewrites (proced-test:rewrites)])
    (check-equal? 2 (length targets))
    (test-user:press! "k")
    (test-user:press! "RET")
    (check-equal? "Sent signal to 2 processes" (proced-test:message))
    (check-equal? 1 signalled)
    (check-equal? #f (marked-buffer))
    (test-runner:wait-until (lambda () (> (proced-test:rewrites) rewrites)))
    (test-runner:wait-until (lambda () (not (exists alive? targets))))
    (proced-test:press-and-wait! "g")
    (check-equal? 1 (length (proced-test:pids)))))

(test "with no row marked, k sends to the row at point; a number answers a signal by number"
  (let ([p (process-of (car (proced-test:pids)))])
    (goto-line! 1)
    (test-user:press! "k")
    (check-equal? "Send signal [1 process] (default TERM): " (question))
    (test-user:type! "9")
    (test-user:press! "M-RET")
    (check-equal? "Sent signal to 1 process" (proced-test:message))
    (test-runner:wait-until (lambda () (not (alive? p))))
    (check-equal? 2 signalled)))

(test "a target that has ended is named as gone, and the others are sent"
  (let ([a (proced-test:start-sleep!)] [b (proced-test:start-sleep!)])
    (test-user:press! "g")
    (test-runner:wait-until (lambda () (equal? (list-sort < (map processes:pid (list a b))) (list-sort < (proced-test:pids)))))
    (goto-line! 1)
    (test-user:press! "C-u 2 m")
    (processes:stop! a)
    (test-runner:wait-until (lambda () (not (alive? a))))
    (test-user:press! "x")
    (test-user:type! "TERM")
    (test-user:press! "M-RET")
    (check-equal? (format "Signal TERM: 1 of 2 signals failed: ~a (sleep): gone" (processes:pid a)) (proced-test:message))
    (test-runner:wait-until (lambda () (not (alive? b))))))

(test "r shows the targets and reads New priority:, sets each nice value and says so; a value the system refuses is named"
  (let ([p (proced-test:start-sleep!)])
    (test-user:press! "g")
    (test-runner:wait-until (lambda () (equal? (list (processes:pid p)) (proced-test:pids))))
    (goto-line! 1)
    (test-user:press! "r")
    (check-equal? "New priority: " (question))
    (check (marked-buffer))
    (test-user:type! "5")
    (test-user:press! "RET")
    (check-equal? "Reniced 1 process" (proced-test:message))
    (check-equal? #f (marked-buffer))
    (check-equal? 4 signalled)
    (proced-test:press-and-wait! "g")
    (check-equal? 5 (system-processes:row-nice (system-processes:row (processes:pid p))))
    (test-user:press! "r")
    (test-user:type! "-5")
    (test-user:press! "RET")
    (check-equal? (format "Renice -5: 1 of 1 renice failed: ~a (sleep): setpriority failed: Permission denied" (processes:pid p))
                  (proced-test:message))
    (processes:stop! p)))

(define (fixture name)
  (string-append (test-runner:plugins-folder) "/system-processes/tests/lib/system-processes-test/fixtures/" name))

;; A tree as /proc is laid out, holding a process with the pid of one the
;; test started but another start, as when the pid has been reused.
(define (reused-tree pid)
  (let ([to (sampler-test:scratch "reused")])
    (sampler-test:copy-tree! (fixture "proc-a") to)
    (sampler-test:copy-tree! (string-append to "/4242") (format "~a/~a" to pid))
    (let ([stat (format "~a/~a/stat" to pid)])
      (sampler-test:write-text! stat
        (let ([text (sampler-test:read-text stat)])
          (string-append (number->string pid) (substring text 4 (string-length text))))))
    to))

(test "a target whose pid now names another process is sent nothing and named as gone"
  (let* ([p (proced-test:start-sleep!)] [pid (processes:pid p)])
    (options:set! proced:filter (lambda (row) (= pid (system-processes:row-pid row))))
    (options:set! system-processes:proc-root (reused-tree pid))
    (test-user:press! "g")
    (test-runner:wait-until (lambda () (equal? (list pid) (proced-test:pids))))
    (check-equal? 4281/100 (system-processes:row-boot-start (system-processes:row pid)))
    (goto-line! 1)
    (test-user:press! "k")
    (test-user:press! "RET")
    (check-equal? (format "Signal TERM: 1 of 1 signal failed: ~a (worker): gone" pid) (proced-test:message))
    (check (alive? p))
    (options:set! system-processes:proc-root "/proc")
    (processes:stop! p)))

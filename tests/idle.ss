(import (tuna) (test) (test-runner) (start-test))
;; The idle Tuna's plugins, so the run's install builds their libraries
;; and compiles them before the test waits on that Tuna; it leaves out
;; console, whose reader would end this Tuna at the end of its input.
(import (timers) (web) (layout) (echo-area) (status-line))

;; ps gives processor time in whole seconds on Linux, so the idle Tuna
;; reads its own, given a form at its console.
(define (processor-seconds r folder name)
  (let ([file (string-append folder "/" name)])
    (start-test:send! r
      (format "(call-with-output-file ~s (lambda (p) (let ([t (current-time 'time-process)]) (write (+ (time-second t) (/ (time-nanosecond t) 1e9)) p))))\n" file))
    (test-runner:wait-until (lambda () (and (file-exists? file) (number? (call-with-input-file file read)))))
    (call-with-input-file file read)))

(define (pause-seconds seconds)
  (suspend (lambda (resume) (fork-task (lambda (restore) (sleep (make-time 'time-duration 0 seconds)) (resume void))))))

(test "an idle Tuna with the user interface loaded and a timer far off uses no processor time"
  (let ([folder (string-append (getenv "HOME") "/idle")])
    (test-runner:make-home! folder)
    (call-with-output-file (string-append folder "/.config/tuna/init.ss")
      (lambda (p)
        (put-string p "(import (tuna) (timers) (web))\n")
        (put-string p "(import (layout) (echo-area) (status-line))\n(timers:run-after 3600 void)\n")
        (put-string p "(call-with-output-file (string-append (getenv \"HOME\") \"/ready\") (lambda (p) (write 'ready p)))\n")
        (put-string p "(import (console))\n"))
      'append)
    (let ([r (start-test:start (start-test:tuna) folder '() '())])
      (test-runner:wait-until (lambda () (file-exists? (string-append folder "/ready"))))
      (let ([before (processor-seconds r folder "before")])
        (pause-seconds 3)
        (let ([used (- (processor-seconds r folder "after") before)])
          (start-test:close-input! r)
          (start-test:wait r)
          ;; An idle loop takes none; reading the time takes a little.
          (check (<= used 0.1)))))))

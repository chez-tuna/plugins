(import (tuna) (test) (test-runner) (options) (buffers) (terminal) (terminal-test))

(define (fake-bash version)
  (let ([folder (format "~a/bash-~a" (getenv "HOME") version)])
    (mkdir folder)
    (let ([path (string-append folder "/bash")])
      (call-with-output-file path
        (lambda (p)
          (put-string p
            (format "#!/bin/sh\nif [ \"$1\" = -c ]; then echo ~a; exit 0; fi\necho \"started:$*:${ENV##*/}:end\"\nexec sleep 600\n"
              version))))
      (chmod path #o755)
      path)))

(define (started-showing? bash line)
  (options:set! terminal:shell (list bash))
  (let ([t (terminal:start #f)])
    (terminal-test:wait-for t ":end")
    (let ([shows? (terminal-test:screen-has? t line)])
      (buffers:kill! t)
      shows?)))

(test "a bash older than 4 starts plainly, without the integration it would not read"
  (check (started-showing? (fake-bash 3) "started:::end")))

(test "a bash of 4 or later starts with the integration: POSIX mode, and ENV naming it"
  (check (started-showing? (fake-bash 5) "started:--posix:inject.bash:end")))

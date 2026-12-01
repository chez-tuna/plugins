(import (tuna) (test) (test-runner) (processes) (program-requests))

(define (home-path name) (string-append (getenv "HOME") "/" name))

(define helper (home-path ".cache/tuna/request"))

(define served '())

(define serving '())

(define holding #f)

;; Each request and the task serving it are kept, and the task waits
;; until the test lets it go, so a test sees the request open.
(define (serve request)
  (set! served (cons request served))
  (set! serving (cons (current-task) serving))
  (suspend (lambda (resume) (set! holding resume))))

(define (release!)
  (let ([resume holding]) (set! holding #f) (resume void)))

(define kind
  (program-requests:define-kind "probe" '("PROBE_COLOUR" "PROBE_UNSET")
    (lambda (request) (string-append "asked: " (car (program-requests:request-arguments request)) "\n"))
    serve))

(define (request-folders)
  (filter (lambda (name) (and (>= (string-length name) 13) (string=? "tuna-request." (substring name 0 13))))
          (directory-list (getenv "TMPDIR"))))

;; A program's requests go in XDG_RUNTIME_DIR, which every test shares,
;; so the programs a test starts get the test's own folder there.
(define (environment . extra)
  (append extra
          (remp (lambda (pair) (assoc (car pair) extra))
                (append (program-requests:environment) (list (cons "XDG_RUNTIME_DIR" (getenv "TMPDIR")))))))

(define-record-type run (fields process status output errors wrapper))

;; The launcher run as a program runs it, with both of its streams
;; through one wrapper.
(define (launch! launcher arguments . extra)
  (let* ([wrapper (program-requests:output-wrapper)] [status (box #f)] [output (box '())] [errors (box '())]
         [keep (lambda (b) (lambda (bytes end) (unless (eof-object? bytes) (set-box! b (cons (utf8->string bytes) (unbox b))))))])
    (make-run
      (processes:start launcher arguments (wrapper (keep output)) (lambda (s) (set-box! status s))
        (processes:options [directory (getenv "HOME")] [environment (apply environment extra)])
        (wrapper (keep errors)))
      status output errors wrapper)))

(define (text-of b) (apply string-append (reverse (unbox b))))

(define (ended r)
  (test-runner:wait-until (lambda () (unbox (run-status r))))
  (unbox (run-status r)))

(define (next-request!)
  (test-runner:wait-until (lambda () (and (pair? served) holding)))
  (car served))

(define (file-text path) (call-with-input-file path get-string-all))

(test "the helper and each kind's launcher are executable shell scripts in Tuna's cache"
  (check-equal? (home-path ".cache/tuna/request-probe") (program-requests:launcher kind))
  (check-equal? (string-append "'" (home-path ".cache/tuna/request-probe") "'") (program-requests:launcher-command kind))
  (for-each
    (lambda (path)
      (check-equal? "#!/bin/sh" (call-with-input-file path get-line))
      (check-equal? #o755 (fxand (get-mode path) #o777)))
    (list helper (program-requests:launcher kind)))
  (check-equal? '("TUNA_REQUEST_TOKEN" "TUNA_PID") (map car (program-requests:environment)))
  (check-equal? 32 (string-length (cdr (assoc "TUNA_REQUEST_TOKEN" (program-requests:environment))))))

(test "a request carries its kind, folder, arguments and the variables its kind names; the kind's text takes its place in the output; the answer is printed and ends the program with 0"
  (set! served '())
  (let* ([r (launch! (program-requests:launcher kind) '("Password for 'x': " "two words") '("PROBE_COLOUR" . "blue"))]
         [request (next-request!)])
    (check-equal? '("probe" "Password for 'x': " "two words" "blue" "" #f)
                  (list (program-requests:request-kind request) (car (program-requests:request-arguments request))
                        (cadr (program-requests:request-arguments request))
                        (program-requests:request-variable request "PROBE_COLOUR") (program-requests:request-variable request "PROBE_UNSET")
                        (program-requests:request-variable request "HOME")))
    (check-equal? (getenv "HOME") (program-requests:request-directory request))
    (check-equal? "asked: Password for 'x': \n" (text-of (run-errors r)))
    (check-equal? '(#t) (map (lambda (name) (file-directory? (string-append (getenv "TMPDIR") "/" name))) (request-folders)))
    (check (program-requests:answer! request "s3cret"))
    (release!)
    (check-equal? 0 (ended r))
    (check-equal? "s3cret" (text-of (run-output r)))
    (check-equal? '() (request-folders))
    (check-equal? #f (program-requests:canceled? (run-wrapper r)))))

(test "a refusal ends the program with 1; a cancel too, and marks its wrapper canceled"
  (set! served '())
  (let* ([r (launch! (program-requests:launcher kind) '("Q"))] [request (next-request!)])
    (check (program-requests:refuse! request))
    (release!)
    (check-equal? 1 (ended r))
    (check-equal? #f (program-requests:canceled? (run-wrapper r))))
  (set! served '())
  (let* ([r (launch! (program-requests:launcher kind) '("Q"))] [request (next-request!)])
    (check (program-requests:cancel! request))
    (release!)
    (check-equal? 1 (ended r))
    (check (program-requests:canceled? (run-wrapper r)))
    (check-equal? '(#f #f) (list (program-requests:answer! request "late") (program-requests:refuse! request)))))

(test "a request cut across two pieces of output is put together; another token's request and other escapes pass through"
  (set! served '())
  (let* ([wrapper (program-requests:output-wrapper)] [received '()]
         [receive (wrapper (lambda (bytes end) (set! received (cons (if (eof-object? bytes) 'eof (utf8->string bytes)) received))))]
         [folder (home-path "cut")]
         [token (cdr (assoc "TUNA_REQUEST_TOKEN" (program-requests:environment)))]
         [sequence (string-append "\x1b;]7563;tuna-request;" token ";" folder "\a\n")])
    (mkdir folder)
    (for-each (lambda (name text) (call-with-output-file (string-append folder "/" name) (lambda (p) (put-string p text))))
              '("kind" "directory" "variables" "arguments")
              (list "probe\n" "/\n" "PROBE_COLOUR=red\n" "Cut?\x0;"))
    (receive (string->utf8 (string-append "before " (substring sequence 0 9))) 10)
    (receive (string->utf8 (string-append (substring sequence 9 (string-length sequence)) "after\n")) 20)
    (receive (string->utf8 "\x1b;]7563;tuna-request;other-token;/tmp/x\a\n") 30)
    (receive (string->utf8 "\x1b;[1m bold\n") 40)
    (check-equal? '("before " "asked: Cut?\nafter\n" "\x1b;]7563;tuna-request;other-token;/tmp/x\a\n" "\x1b;[1m bold\n")
                  (reverse received))
    (let ([request (next-request!)])
      (check-equal? '("red" #f) (list (program-requests:request-variable request "PROBE_COLOUR") (program-requests:closed? request)))
      (receive (eof-object) 50)
      (check-equal? 'eof (car received))
      (check (program-requests:closed? request))
      (test-runner:wait-until (lambda () (eq? 'done (task-state (car serving))))))))

(test "SIGTERM makes the helper take its folder out and write an end, which closes the request and cancels the task serving it"
  (set! served '())
  (let* ([r (launch! (program-requests:launcher kind) '("Touch your key") '("PROBE_COLOUR" . "none"))] [request (next-request!)]
         [task (car serving)])
    (processes:signal! (run-process r) (processes:signal term))
    (check-equal? 1 (ended r))
    (test-runner:wait-until (lambda () (program-requests:closed? request)))
    (test-runner:wait-until (lambda () (eq? 'done (task-state task))))
    (check-equal? '() (request-folders))
    (let ([errors (text-of (run-errors r))] [asked "asked: Touch your key\n"])
      (check-equal? asked (substring errors 0 (min (string-length asked) (string-length errors)))))))

(test "stopping the program, as k in a command log does, leaves no folder behind; its requests close once its starter says it has ended"
  (set! served '())
  (let* ([r (launch! (program-requests:launcher kind) '("Q"))] [request (next-request!)] [task (car serving)])
    (processes:stop! (run-process r))
    (ended r)
    (test-runner:wait-until (lambda () (null? (request-folders))))
    (check-equal? #f (program-requests:closed? request))
    (program-requests:program-ended! (run-wrapper r))
    (check (program-requests:closed? request))
    (test-runner:wait-until (lambda () (eq? 'done (task-state task))))))

(test "a request of a kind that is not defined is refused"
  (let* ([r (launch! helper '("nothing" "" "Q"))])
    (check-equal? 1 (ended r))
    (check-equal? '("" ()) (list (text-of (run-errors r)) (request-folders)))))

(test "the helper gives up, exiting 1 and leaving no folder, when Tuna's process is gone"
  (let* ([r (launch! (program-requests:launcher kind) '("Q") '("TUNA_PID" . "999999999"))])
    (check-equal? 1 (ended r))
    (check-equal? '() (request-folders))))

(test "the helper gives up as well when Tuna's process is gone and nothing reads its requests"
  (let* ([status-file (string-append (getenv "TMPDIR") "/helper-status")]
         [r (launch! "/bin/sh" (list "-c" "(\"$0\" Q 2>&1 >/dev/null; echo $? >\"$1\") | true" (program-requests:launcher kind) status-file)
                     '("TUNA_PID" . "999999999"))])
    (ended r)
    (test-runner:wait-until (lambda () (file-exists? status-file)))
    (check-equal? '("1\n" ()) (list (call-with-input-file status-file get-string-all) (request-folders)))))

(test "a second kind of an existing name raises, and its arguments are checked"
  (check-raises (test-runner:raised-with 'program-requests:define-kind "not a name of letters, digits and -")
    (program-requests:define-kind "a b" '() (lambda (r) #f) serve))
  (check-raises (test-runner:raised-with 'program-requests:define-kind "not a list of strings")
    (program-requests:define-kind "x" '(PROBE) (lambda (r) #f) serve))
  (load-module! '(program-requests-test))
  (check-raises (test-runner:raised-with 'program-requests:define-kind "a kind of that name is defined already")
    (program-requests:define-kind "second" '() (lambda (r) #f) serve)))

(import (tuna) (test) (test-runner) (plugins) (processes) (options) (timers) (buffers) (document) (ask) (unix-socket)
        (server-test) (server client))

(server-test:use-own-runtime-folder!)

(import (server))

(test-runner:wait-until (lambda () (server:address)))

(define address (server:address))

(define (remote . arguments) (server-test:remote arguments))

(define (string-prefix? prefix s)
  (and (<= (string-length prefix) (string-length s)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n) (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(test "tuna --remote prints what the code writes as it comes, then each value on a line of its own; the void value writes nothing"
  (let-values ([(status output errors) (remote "(display \"partial\")" "(values 5 \"five\" (if #f #f))")])
    (check-equal? 0 status)
    (check-equal? "" errors)
    (check-equal? "partial\n5\n\"five\"\n" output)))

(test "values are written as write writes them, shared structure labelled"
  (let-values ([(status output errors) (remote "(let ([x (list 1)]) (list x x 'a #\\b))")])
    (check-equal? "(#0=(1) #0# a #\\b)\n" output)))

(test "with no expression the code is standard input, so a quote needs no shell quoting"
  (let-values ([(status output errors) (server-test:remote '() "(define server-test-x 'it)\n(list server-test-x \"isn't\")\n")])
    (check-equal? 0 status)
    (check-equal? "(it \"isn't\")\n" output)))

(test "the code runs as the REPL, whose definitions stay for the next connection"
  (remote "(define server-test-kept 41)")
  (let-values ([(status output errors) (remote "(list (current-owner) (+ server-test-kept 1))")])
    (check-equal? "((repl) 42)\n" output)))

(test "a raise prints the condition on standard error and exits 1; the forms after it do not run, and what was written stays"
  (putprop 'server-test 'after #f)
  (let-values ([(status output errors) (remote "(display \"written\")" "(error 'check \"bad value\" 7)" "(putprop 'server-test 'after #t)")])
    (check-equal? 1 status)
    (check-equal? "written\n" output)
    (check-equal? "! check: bad value with irritant 7\n" errors)
    (check-equal? #f (getprop 'server-test 'after))))

(test "--module evaluates inside a loaded module, as the module; a name that is not one is refused"
  (let-values ([(status output errors) (remote "--module=(server)" "(list (current-owner) (%default-path))")])
    (check-equal? 0 status)
    (check-equal? (format "((server) ~s)\n" address) output))
  (let-values ([(status output errors) (remote "--module=(no such module)" "1")])
    (check-equal? 1 status)
    (check-equal? "! (no such module) is not a loaded module\n" errors)))

(test "the code reads an empty input, so a read returns the end of file at once"
  (let-values ([(status output errors) (remote "(eof-object? (read))")])
    (check-equal? "#t\n" output)))

(test "a warning goes to standard error with the output, and the form goes on to its value"
  (let-values ([(status output errors) (remote "(begin (warning 'check \"careful\") 5)")])
    (check-equal? 0 status)
    (check-equal? "5\n" output)
    (check-equal? "check: careful\n" errors)))

(test "with no target named, tuna --remote lists the running Tunas on standard error and exits 2, reaching none"
  (let-values ([(status output errors) (server-test:remote '("'unreached") "" '(("TUNA_SOCKET" . #f)))])
    (check-equal? 2 status)
    (check-equal? "" output)
    (check (string-prefix? "No Tuna named: pass --to=PID or --to=PATH" errors))
    (check (contains? errors (format "\n~a\t" (get-process-id))))
    (check (contains? errors (format "\t~a\n" address)))))

(test "--list prints each running Tuna's process id, start time, folder, configuration and socket"
  (let-values ([(status output errors) (remote "--list")])
    (check-equal? 0 status)
    (check (string-prefix? "PID\tSTARTED\tFOLDER\tCONFIGURATION\tSOCKET\n" output))
    (check (contains? output (format "\n~a\t" (get-process-id))))
    (check (contains? output (format "\t~a\t~a\t~a\n" (current-directory) (plugins:configuration-file) address)))))

(test "--to=PID reaches the Tuna of that process id, and an unknown flag is refused"
  (let-values ([(status output errors) (server-test:remote (list (format "--to=~a" (get-process-id)) "'found") "" '(("TUNA_SOCKET" . #f)))])
    (check-equal? "found\n" output))
  (let-values ([(status output errors) (remote "--nonsense" "1")])
    (check-equal? 2 status)
    (check-equal? "tuna --remote: unknown flag --nonsense\n" errors)))

(test "a socket file that refuses a connection is deleted by the client that finds it"
  (let ([stale (string-append (server/client:socket-folder) "/0000000000000000")])
    (unix-socket-close! (unix-listen stale))
    (remote "--list")
    (check (not (file-exists? stale)))))

(test "describe tells the process id, version, configuration, folder, start time and methods"
  (let ([answer (car (server-test:raw-client address '("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"describe\"}")))])
    (check-equal? (get-process-id) (server-test:ref answer "result" "pid"))
    (check-equal? (plugins:configuration-file) (server-test:ref answer "result" "configuration"))
    (check-equal? (current-directory) (server-test:ref answer "result" "directory"))
    (check (string? (server-test:ref answer "result" "version")))
    (check (<= (server-test:ref answer "result" "started") (time-second (current-time 'time-utc))))
    (check-equal? '#("describe" "eval") (server-test:ref answer "result" "methods"))))

(define (eval-line id code)
  (format "{\"jsonrpc\":\"2.0\",\"id\":~a,\"method\":\"eval\",\"params\":{\"code\":~s}}" id code))

(define (methods-and-ids messages)
  (map (lambda (m) (list (or (server-test:ref m "method") 'answer) (or (server-test:ref m "id") (server-test:ref m "params" "id"))))
       messages))

(test "output comes as notifications naming the request and the stream, before the answer"
  (let ([messages (server-test:raw-client address
                    (list (eval-line 3 "(display \"a\") (flush-output-port) (display \"b\" (current-error-port)) 'v")))])
    (check-equal? '(("output" 3) ("output" 3) (answer 3)) (methods-and-ids messages))
    (check-equal? '(("out" "a") ("err" "b"))
      (map (lambda (m) (list (server-test:ref m "params" "stream") (server-test:ref m "params" "text"))) (list (car messages) (cadr messages))))
    (check-equal? '#("v") (server-test:ref (caddr messages) "result" "values"))))

(test "a raise answers -32000 with the condition's text, and its who, message and written irritants as data"
  (let ([answer (car (server-test:raw-client address (list (eval-line 1 "(error 'check \"bad ~a\" \"value\" 7)"))))])
    (check-equal? -32000 (server-test:ref answer "error" "code"))
    (check-equal? "check: bad ~a with irritants (\"value\" 7)" (server-test:ref answer "error" "message"))
    (check-equal? '(("who" . "check") ("message" . "bad ~a") ("irritants" . #("\"value\"" "7")))
      (server-test:ref answer "error" "data"))))

(test "one connection's evaluations run one after another, each waiting for the one before"
  (putprop 'server-test 'order '())
  (let ([messages (server-test:raw-client address
                    (list (eval-line 1 "(timers:sleep 0.3) (putprop 'server-test 'order (cons 1 (getprop 'server-test 'order))) 'first")
                          (eval-line 2 "(putprop 'server-test 'order (cons 2 (getprop 'server-test 'order))) 'second")))])
    (check-equal? '((answer 1) (answer 2)) (methods-and-ids messages))
    (check-equal? '(2 1) (getprop 'server-test 'order))))

(test "$/cancelRequest cancels the evaluation, which unwinds and answers -32800"
  (putprop 'server-test 'unwound #f)
  (let ([messages (server-test:raw-client address
                    (list (eval-line 1 "(display \"started\") (flush-output-port) (guard (e [#t (putprop 'server-test 'unwound #t) (raise e)]) (timers:sleep 30))")
                          "wait-for started"
                          "{\"jsonrpc\":\"2.0\",\"method\":\"$/cancelRequest\",\"params\":{\"id\":1}}"))])
    (check-equal? -32800 (server-test:ref (car (last-pair messages)) "error" "code"))
    (check (getprop 'server-test 'unwound))))

(test "a question the code asks is asked in Tuna through ask, and the client is told it is asked and answered"
  (let ([asked #f] [resume-reader #f])
    (options:set! ask:y-or-n-reader
      (lambda (question) (set! asked question) (suspend (lambda (resume) (set! resume-reader resume)))))
    (let ([client (spawn-task (lambda (restore) (server-test:raw-client address (list (eval-line 1 "(ask:y-or-n? \"Go on?\")")))))])
      (test-runner:wait-until (lambda () resume-reader))
      (check-equal? "Go on?" asked)
      (resume-reader (lambda () #t))
      (let ([messages (test-runner:join client)])
        (check-equal? '(("asking" 1) ("answered" 1) (answer 1)) (methods-and-ids messages))
        (check-equal? "Go on?" (server-test:ref (car messages) "params" "question"))
        (check-equal? '#("#t") (server-test:ref (caddr messages) "result" "values"))))
    (options:unset! ask:y-or-n-reader)))

(test "tuna --remote says on standard error that Tuna asks a question, which is answered in Tuna"
  (options:set! ask:y-or-n-reader (lambda (question) #t))
  (let-values ([(status output errors) (remote "(ask:y-or-n? \"Go on?\")")])
    (check-equal? 0 status)
    (check-equal? "#t\n" output)
    (check-equal? "Tuna asks: Go on? (answer in Tuna)\n" errors))
  (options:unset! ask:y-or-n-reader))

(test "cancelling an evaluation that waits on a question ends the question, and the client is told it was answered"
  (let ([unwound #f])
    (options:set! ask:y-or-n-reader
      (lambda (question) (guard (e [#t (set! unwound #t) (raise e)]) (suspend (lambda (resume) (void))))))
    (let ([messages (server-test:raw-client address
                      (list (eval-line 1 "(ask:y-or-n? \"Go on?\")")
                            "wait-for asking"
                            "{\"jsonrpc\":\"2.0\",\"method\":\"$/cancelRequest\",\"params\":{\"id\":1}}"))])
      (check-equal? '(("asking" 1) ("answered" 1) (answer 1)) (methods-and-ids messages))
      (check-equal? -32800 (server-test:ref (caddr messages) "error" "code"))
      (check unwound))
    (options:unset! ask:y-or-n-reader)))

(test "when a connection ends, its evaluations are cancelled, the running one and those waiting behind it"
  (putprop 'server-test 'ended '())
  (server-test:raw-client address
    (list (eval-line 1 "(guard (e [#t (putprop 'server-test 'ended (cons 1 (getprop 'server-test 'ended))) (raise e)]) (display \"running\") (flush-output-port) (timers:sleep 30))")
          (eval-line 2 "(putprop 'server-test 'ended (cons 'ran (getprop 'server-test 'ended)))")
          "wait-for running"
          "close"))
  (test-runner:wait-until (lambda () (equal? '(1) (getprop 'server-test 'ended))))
  (test-runner:wait-for-batch)
  (check-equal? '(1) (getprop 'server-test 'ended)))

(test "Ctrl-C cancels the evaluation and the client exits 1; a second Ctrl-C closes the connection and the client exits 2"
  (define (interrupted code times)
    (putprop 'server-test 'running #f)
    (let* ([errors '()] [status #f]
           [p (processes:start (server-test:tuna) (list "--remote" code) (lambda (bytes end) (void))
                (lambda (s) (set! status s))
                (processes:options [separate-stderr #t])
                (lambda (bytes end) (unless (eof-object? bytes) (set! errors (cons (utf8->string bytes) errors)))))])
      (test-runner:wait-until (lambda () (getprop 'server-test 'running)))
      (let loop ([n times])
        (unless (= n 0)
          (processes:signal! p 'int)
          (timers:sleep 0.2)
          (loop (- n 1))))
      (test-runner:wait-until (lambda () status))
      (list status (apply string-append (reverse errors)))))
  (check-equal? '(1 "! the evaluation was cancelled\n")
    (interrupted "(putprop 'server-test 'running #t) (timers:sleep 30)" 1))
  (check-equal? '(2 "tuna: the connection to Tuna ended before its answer\n")
    (interrupted "(putprop 'server-test 'running #t) (guard (e [#t (timers:sleep 3) 'late]) (timers:sleep 30))" 2)))

(test "every connection's messages go to one events log, *server events*, each line naming its connection by the client's process id"
  (let ([p (processes:start (server-test:tuna) '("--remote" "'logged") (lambda (bytes end) (void)))])
    (test-runner:wait-until (lambda () (processes:status p)))
    (let ([text (document:text (buffers:document (buffers:find "*server events*")))]
          [prefix (format "remote ~a " (processes:pid p))])
      (check (contains? text (string-append prefix "<-- {\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"eval\",\"params\":{\"code\":\"'logged\"")))
      (check (contains? text (string-append prefix "--> {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"values\":[\"logged\"]}}"))))))

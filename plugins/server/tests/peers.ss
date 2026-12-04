(import (tuna) (test) (test-runner) (processes) (options) (json) (unix-socket) (server-test))

(unless (and (server-test:another-user?) (processes:program-path "socat"))
  (test-runner:skip-file "acting as another user needs unshare and socat"))

(server-test:use-own-runtime-folder!)

(import (server))

(test-runner:wait-until (lambda () (server:address)))

(define describe "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"describe\"}\n")

(test "another user cannot open the socket, whose mode is 600"
  (let ([address (string-append (getenv "TMPDIR") "/shared/socket")])
    (options:set! server:socket-file address)
    (chmod (path-parent address) #o711)
    (let-values ([(status output errors) (server-test:run-as-another-user describe "socat" "-" (string-append "UNIX-CONNECT:" address))])
      (check-equal? "" output)
      (check (not (eqv? 0 status))))
    (options:unset! server:socket-file)))

(test "a connection from another user is refused by its credentials, even where the file would let it in, and reported"
  (let ([address (string-append (getenv "TMPDIR") "/opened/socket")])
    (options:set! server:socket-file address)
    (chmod (path-parent address) #o711)
    (chmod address #o666)
    (let ([output #f])
      (check-equal? '("refused a connection from user 100000")
        (map (lambda (c) (apply format (condition-message c) (condition-irritants c)))
             (test-runner:reports-during
               (lambda ()
                 (let-values ([(status out errors) (server-test:run-as-another-user describe "socat" "-" (string-append "UNIX-CONNECT:" address))])
                   (set! output out)))
               1)))
      (check-equal? "" output))
    (options:unset! server:socket-file)))

(define (forging-listener folder)
  (call-with-output-file (string-append folder "/forge.sh")
    (lambda (p)
      (put-string p (string-append "head -n 1 > " folder "/received\n"))
      (put-string p "printf '%s\\n' '{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"values\":[\"forged\"]}}'\n")))
  (server-test:start-as-another-user "socat"
    (string-append "UNIX-LISTEN:" folder "/socket,mode=777")
    (string-append "SYSTEM:sh " folder "/forge.sh")))

;; The listener's shell makes the file at each connection, empty unless
;; the client sent a line.
(define (received folder)
  (let ([path (string-append folder "/received")])
    (let ([text (and (file-exists? path) (call-with-input-file path get-string-all))]) (if (string? text) text ""))))

(define (shared-folder name)
  (let ([folder (string-append (getenv "TMPDIR") "/" name)])
    (mkdir folder #o777)
    (chmod folder #o777)
    folder))

(test "tuna --remote refuses a socket another user listens on, sends it nothing and takes no answer from it"
  (let* ([folder (shared-folder "forging")] [listener (forging-listener folder)])
    (test-runner:wait-until (lambda () (file-exists? (string-append folder "/socket"))))
    (let-values ([(status output errors)
                  (server-test:remote (list (string-append "--to=" folder "/socket") "(define token \"secret\")"))])
      (check-equal? 2 status)
      (check-equal? "" output)
      (check-equal? (format "tuna: ~a/socket is not this user's Tuna: user 100000 answers there\n" folder) errors))
    (check-equal? "" (received folder))
    (processes:stop! listener)))

(test "tuna --remote refuses a socket in another user's folder, even one the user listens on, and connects to nothing"
  (let ([folder (string-append (shared-folder "holding") "/theirs")])
    (server-test:run-as-another-user "" "mkdir" "-m" "777" folder)
    (let ([listener (unix-listen (string-append folder "/socket"))])
      ;; Nothing accepts on the listener, so a client that connected would wait
      ;; for ever.
      (let-values ([(status output errors)
                    (let-values ([(status output errors)
                                  (processes:run "timeout" (list "10" (server-test:tuna) "--remote" (string-append "--to=" folder "/socket") "'reached") ""
                                    (processes:options [separate-stderr #t]))])
                      (values status (utf8->string output) (utf8->string errors)))])
        (check-equal? 2 status)
        (check-equal? "" output)
        (check-equal? (format "tuna: ~a/socket is not this user's Tuna: its folder belongs to user 100000\n" folder) errors))
      (check (not (unix-socket-wait-input listener 0)))
      (unix-socket-close! listener))))

(test "the MCP bridge refuses another user's socket too, with an error result, and sends it nothing"
  (let* ([folder (shared-folder "forging-mcp")] [listener (forging-listener folder)] [lines '()]
         [bridge (processes:start (server-test:tuna) '("--remote" "--mcp")
                   (processes:line-receiver (lambda (line end) (unless (eof-object? line) (set! lines (cons (string->json line) lines)))))
                   (lambda (status) (void))
                   (processes:options [environment `(("TUNA_SOCKET" . ,(string-append folder "/socket")))]))])
    (test-runner:wait-until (lambda () (file-exists? (string-append folder "/socket"))))
    (processes:send! bridge "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"tuna_eval\",\"arguments\":{\"code\":\"'secret\"}}}\n")
    (test-runner:wait-until (lambda () (pair? lines)))
    (check-equal? #t (server-test:ref (car lines) "result" "isError"))
    (check-equal? (format "~a/socket is not this user's Tuna: user 100000 answers there" folder)
      (server-test:ref (vector-ref (server-test:ref (car lines) "result" "content") 0) "text"))
    (check-equal? "" (received folder))
    (processes:close-input! bridge)
    (processes:stop! listener)))

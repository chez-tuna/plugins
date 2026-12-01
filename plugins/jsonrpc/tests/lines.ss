(import (tuna) (test) (test-runner) (processes) (jsonrpc) (jsonrpc-test servers))

(define (starts? prefix line)
  (and (>= (string-length line) (string-length prefix)) (string=? prefix (substring line 0 (string-length prefix)))))

(define notified '())

(define exited #f)

(define-values (c c-record)
  (jsonrpc-test/servers:start! "agent"
    (jsonrpc:handlers
      [notification (lambda (c method params) (set! notified (cons (cons method params) notified)))]
      [exit (lambda (c status) (set! exited status))])
    (jsonrpc:framing lines)))

(test "a lines connection hands each line the program writes to the handlers, and logs it"
  (check-equal? "sent" (jsonrpc:request c "notify" '(("methods" . #("session/update")))))
  (check-equal? '(("session/update" ("n" . 1))) notified)
  (check (member "<-- {\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"n\":1}}"
                 (jsonrpc-test/servers:log-lines c))))

(test "a request on a lines connection reaches the program as one line"
  (check-equal? '(("a" . 1)) (jsonrpc:request c "echo" '(("a" . 1))))
  (check (member "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"echo\",\"params\":{\"a\":1}}"
                 (jsonrpc-test/servers:record-of c-record)))
  (check (member "--> {\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"echo\",\"params\":{\"a\":1}}"
                 (jsonrpc-test/servers:log-lines c))))

(test "a line that is not JSON is logged, and reading goes on"
  (check-equal? "written" (jsonrpc:request c "raw" '(("texts" . #("starting up\r\n" "\n")))))
  (check-equal? '#(2) (jsonrpc:request c "echo" '#(2)))
  (check-equal? '("<-- starting up" "not JSON: unexpected #\\s at position 0")
    (filter (lambda (line) (or (string=? line "<-- starting up") (starts? "not JSON: " line)))
            (jsonrpc-test/servers:log-lines c))))

(test "output that ends mid-line is logged as cut, and nothing is delivered for it"
  (set! notified '())
  (jsonrpc:request-async c "exit" '(("status" . 0) ("texts" . #("{\"jsonrpc\":\"2.0\",\"method\":\"cut")))
    (lambda (v) (void)) (lambda (e) (void)))
  (test-runner:wait-until (lambda () exited))
  (check-equal? '() notified)
  (check-equal? '("cut: {\"jsonrpc\":\"2.0\",\"method\":\"cut")
    (filter (lambda (line) (starts? "cut: " line)) (jsonrpc-test/servers:log-lines c))))

(test "jsonrpc:framing names a framing, refuses a misspelling, and jsonrpc:start refuses what is not one"
  (check-equal? '(content-length lines) (list (jsonrpc:framing content-length) (jsonrpc:framing lines)))
  (check-raises (lambda (e) (and (syntax-violation? e) (string=? "universe of framing does not include specified symbol" (condition-message e))))
    (load-module! '(jsonrpc-test misspelled-framing)))
  (check-raises assertion-violation? (jsonrpc:start "x" '("true") (jsonrpc:handlers) (processes:options) 'line))
  (check-raises assertion-violation? (jsonrpc:start "x" '("true") (jsonrpc:handlers) #f (jsonrpc:framing lines))))

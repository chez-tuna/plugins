(import (tuna) (test) (test-runner) (processes) (json) (server-test))

(server-test:use-own-runtime-folder!)

(import (server))

(test-runner:wait-until (lambda () (server:address)))

(define-record-type bridge
  (fields process (mutable lines) (mutable status)))

(define (start-bridge environment)
  (let ([b #f])
    (set! b (make-bridge
              (processes:start (server-test:tuna) '("--remote" "--mcp")
                (processes:line-receiver
                  (lambda (line end)
                    (unless (eof-object? line) (bridge-lines-set! b (append (bridge-lines b) (list (string->json line)))))))
                (lambda (status) (bridge-status-set! b status))
                (processes:options [environment environment]))
              '() #f))
    b))

(define (send! b text) (processes:send! (bridge-process b) (string-append text "\n")))

(define (answer b id)
  (test-runner:wait-until
    (lambda () (exists (lambda (m) (and (equal? (server-test:ref m "id") id) (not (server-test:ref m "method")))) (bridge-lines b))))
  (find (lambda (m) (and (equal? (server-test:ref m "id") id) (not (server-test:ref m "method")))) (bridge-lines b)))

(define (call-line id tool arguments . meta)
  (json->string
    `(("jsonrpc" . "2.0") ("id" . ,id) ("method" . "tools/call")
      ("params" ("name" . ,tool) ("arguments" . ,arguments) ,@(if (null? meta) '() `(("_meta" . ,(car meta))))))))

(define (text-of answer) (server-test:ref (vector-ref (server-test:ref answer "result" "content") 0) "text"))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n) (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(define (list-index p l)
  (let loop ([l l] [i 0]) (cond [(null? l) #f] [(p (car l)) i] [else (loop (cdr l) (+ i 1))])))

(define the-bridge (start-bridge #f))

(test "initialize answers the protocol version asked, the tools capability and Tuna's name"
  (send! the-bridge "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2025-06-18\",\"capabilities\":{},\"clientInfo\":{\"name\":\"test\",\"version\":\"1\"}}}")
  (send! the-bridge "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")
  (let ([a (answer the-bridge 1)])
    (check-equal? "2025-06-18" (server-test:ref a "result" "protocolVersion"))
    (check-equal? '(("tools")) (server-test:ref a "result" "capabilities"))
    (check-equal? "tuna" (server-test:ref a "result" "serverInfo" "name"))))

(test "tools/list offers tuna_eval, which needs code, and tuna_list"
  (send! the-bridge "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\"}")
  (let ([tools (server-test:ref (answer the-bridge 2) "result" "tools")])
    (check-equal? '("tuna_eval" "tuna_list") (map (lambda (t) (server-test:ref t "name")) (vector->list tools)))
    (check-equal? '#("code") (server-test:ref (vector-ref tools 0) "inputSchema" "required"))
    (check-equal? '("code" "module" "tuna")
      (map car (server-test:ref (vector-ref tools 0) "inputSchema" "properties")))))

(test "tuna_eval returns the output and the values as text, in the Tuna whose TUNA_SOCKET the bridge has"
  (send! the-bridge (call-line 3 "tuna_eval" '(("code" . "(display \"out\") (list (get-process-id) 'v)"))))
  (let ([a (answer the-bridge 3)])
    (check-equal? #f (server-test:ref a "result" "isError"))
    (check-equal? (format "out\n(~a v)\n" (get-process-id)) (text-of a))))

(test "with a progress token, each piece of output is a progress notification with a growing number, before the result"
  (send! the-bridge (call-line 4 "tuna_eval" '(("code" . "(display \"one\") (flush-output-port) (display \"two\") 'done")) '(("progressToken" . "p4"))))
  (answer the-bridge 4)
  (let ([progress (filter (lambda (m) (equal? (server-test:ref m "params" "progressToken") "p4")) (bridge-lines the-bridge))])
    (check-equal? '((1 "one") (2 "two"))
      (map (lambda (m) (list (server-test:ref m "params" "progress") (server-test:ref m "params" "message"))) progress))
    (check (< (list-index (lambda (m) (eq? m (cadr progress))) (bridge-lines the-bridge))
              (list-index (lambda (m) (equal? (server-test:ref m "id") 4)) (bridge-lines the-bridge))))))

(test "a raise is an error result holding the condition"
  (send! the-bridge (call-line 5 "tuna_eval" '(("code" . "(car 1)"))))
  (let ([a (answer the-bridge 5)])
    (check-equal? #t (server-test:ref a "result" "isError"))
    (check-equal? "! car: 1 is not a pair\n" (text-of a))))

(test "notifications/cancelled cancels the evaluation in Tuna, and no result is sent for it"
  (putprop 'server-test 'unwound #f)
  (putprop 'server-test 'running #f)
  (send! the-bridge (call-line 6 "tuna_eval"
                  '(("code" . "(putprop 'server-test 'running #t) (guard (e [#t (putprop 'server-test 'unwound #t) (raise e)]) (timers:sleep 30))"))))
  (test-runner:wait-until (lambda () (getprop 'server-test 'running)))
  (send! the-bridge "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/cancelled\",\"params\":{\"requestId\":6,\"reason\":\"timed out\"}}")
  (test-runner:wait-until (lambda () (getprop 'server-test 'unwound)))
  (send! the-bridge "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"ping\"}")
  (check-equal? '() (server-test:ref (answer the-bridge 7) "result"))
  (check (not (exists (lambda (m) (equal? (server-test:ref m "id") 6)) (bridge-lines the-bridge)))))

(test "tuna_list lists the running Tunas"
  (send! the-bridge (call-line 8 "tuna_list" '()))
  (check (contains? (text-of (answer the-bridge 8)) (format "\n~a\t" (get-process-id)))))

(test "an unknown method is answered method not found, and a line that is not JSON a parse error"
  (send! the-bridge "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"resources/list\"}")
  (check-equal? -32601 (server-test:ref (answer the-bridge 9) "error" "code"))
  (send! the-bridge "not json")
  (test-runner:wait-until (lambda () (exists (lambda (m) (equal? (server-test:ref m "error" "code") -32700)) (bridge-lines the-bridge)))))

(test "the bridge ends when its input ends"
  (processes:close-input! (bridge-process the-bridge))
  (test-runner:wait-until (lambda () (bridge-status the-bridge)))
  (check-equal? 0 (bridge-status the-bridge)))

(test "a bridge with no TUNA_SOCKET reaches a Tuna only by its process id, and otherwise lists them in an error"
  (let ([b (start-bridge '(("TUNA_SOCKET" . #f)))])
    (send! b (call-line 1 "tuna_eval" '(("code" . "'unreached"))))
    (let ([a (answer b 1)])
      (check-equal? #t (server-test:ref a "result" "isError"))
      (check (contains? (text-of a) "No Tuna named"))
      (check (contains? (text-of a) (format "\n~a\t" (get-process-id)))))
    (send! b (call-line 2 "tuna_eval" `(("code" . "'reached") ("tuna" . ,(get-process-id)))))
    (check-equal? "reached\n" (text-of (answer b 2)))
    (processes:close-input! (bridge-process b))
    (test-runner:wait-until (lambda () (bridge-status b)))))

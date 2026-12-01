#!tuna
(import (jsonrpc) (json-rpc) (jsonrpc-test servers))

(define %self (current-owner))

(define %noted '())

(define (%note! event) (set! %noted (cons event %noted)))

(define (noted) (reverse %noted))

(define %ends '())

(define (ends) (reverse %ends))

(define %skipped '())

(define (skip! key) (set! %skipped (cons key %skipped)))

(define (%key params)
  (let ([pair (and (list? params) (assoc "key" params))])
    (and pair (cdr pair))))

(define (%answer c method params)
  (%note! (list 'request method (%key params)))
  (cond
    [(string=? method "hold") (suspend (lambda (resume) (void)))]
    [(member (%key params) %skipped) jsonrpc:already-answered]
    [else "allow"]))

(define %handlers
  (jsonrpc:handlers
    [request %answer]
    [notification (lambda (c method params)
                    (%note! (list 'notification method))
                    (set! %ends (cons (cons method (jsonrpc:output-end c)) %ends)))]
    [cancel (lambda (c id)
              (%note! (list 'cancel id))
              (jsonrpc:notify c "$/cancelRequest" (list (cons "id" id))))]
    [orphan (lambda (c response)
              (%note! (list 'orphan (json-rpc-response-id response)
                        (cond
                          [(json-rpc-response-error response) => (lambda (e) (list 'error (json-rpc-error-code e)))]
                          [else (list 'result (json-rpc-response-result response))]))))]
    [exit (lambda (c status) (%note! (list 'exit status)))]))

(define (start!)
  (call-as-owner %self
    (lambda ()
      (let-values ([(c record) (jsonrpc-test/servers:start-for-user! "agent" %handlers)])
        (list c record)))))

(define (start-own!)
  (call-as-owner %self (lambda () (jsonrpc-test/servers:start "own" (jsonrpc:handlers)))))

(define (request-in-task c method params)
  (call-as-owner %self
    (lambda ()
      (spawn-task (lambda (restore) (jsonrpc-test/servers:raised (lambda () (jsonrpc:request c method params))))))))

(define (follow! c from)
  (call-as-owner %self (lambda () (jsonrpc:follow! c from %handlers))))

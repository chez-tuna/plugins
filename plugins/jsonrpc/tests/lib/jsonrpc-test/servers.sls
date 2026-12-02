#!tuna
(import (buffers) (document) (processes) (jsonrpc) (json-rpc) (test-runner))

(define %records 0)

;; The stand-in server is a Chez script, not a test file, so it sits in
;; lib/, found beside this module; it finds its libraries where this Tuna
;; does.
(define (%fake-server framing)
  (set! %records (+ %records 1))
  (let ([record (format "~a/record-~a" (getenv "HOME") %records)])
    (values
      (list (car (command-line)) "--script"
            (string-append (path-parent (path-parent (module-file '(jsonrpc-test servers)))) "/fake-server.ss")
            (test-runner:roots-file) record (symbol->string framing))
      record)))

(define start!
  (case-lambda
    [(name handlers)
     (let-values ([(command record) (%fake-server (jsonrpc:framing content-length))])
       (values (jsonrpc:start name command handlers) record))]
    [(name handlers framing)
     (let-values ([(command record) (%fake-server framing)])
       (values (jsonrpc:start name command handlers (processes:options) framing) record))]))

(define start
  (case-lambda
    [(name handlers) (let-values ([(c record) (start! name handlers)]) c)]
    [(name handlers framing) (let-values ([(c record) (start! name handlers framing)]) c)]))

(define (record-of path)
  (if (file-exists? path)
      (call-with-input-file path
        (lambda (p)
          (let loop ([lines '()])
            (let ([line (get-line p)])
              (if (eof-object? line) (reverse lines) (loop (cons line lines)))))))
      '()))

(define (wait-for-records path count)
  (test-runner:wait-until (lambda () (>= (length (record-of path)) count))))

(define (log-text c) (document:text (buffers:document (jsonrpc:events-buffer c))))

(define (log-lines c)
  (let loop ([s (log-text c)] [lines '()] [start 0] [i 0])
    (cond
      [(= i (string-length s)) (reverse lines)]
      [(char=? (string-ref s i) #\newline) (loop s (cons (substring s start i) lines) (+ i 1) (+ i 1))]
      [else (loop s lines start (+ i 1))])))

(define (raised thunk)
  (guard (c [(json-rpc-error? c) (list 'json-rpc-error (json-rpc-error-code c) (condition-message c))]
            [(jsonrpc:ended? c) (list 'ended (jsonrpc:ended-status c))]
            [(jsonrpc:timeout? c) (list 'timeout (jsonrpc:timeout-method c))])
    (thunk)))

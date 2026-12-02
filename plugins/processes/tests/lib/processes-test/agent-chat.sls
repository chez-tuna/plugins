#!tuna
(import (processes) (buffers) (document))

(define %self (current-owner))
(define %transcript (buffers:make "*pi*" ""))
(define %process #f)

(define (agent) %process)

(define (%add-line! line end)
  (unless (eof-object? line)
    (let ([text-end (- (document:length (buffers:document %transcript)) 1)])
      (buffers:replace! %transcript text-end text-end (string-append line "\n")))))

(define (chat)
  (let ([process (call-as-owner %self
                   (lambda ()
                     (processes:start "pi" '("--mode" "rpc") (processes:line-receiver %add-line!)
                       (lambda (status) (set! %process #f))
                       (processes:options [separate-stderr #t]))))])
    (set! %process process)
    (processes:set-buffer! process %transcript)))

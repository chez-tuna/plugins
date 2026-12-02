#!tuna
(import (tuna) (keys) (completion) (acp-picker) (test-runner) (completion-test picking))

(define (settled)
  (test-runner:wait-until
    (lambda () (let ([s (completion-test/picking:session)]) (and s (not (completion:session-busy? s)))))))

(define (rows)
  (settled)
  (let* ([s (completion-test/picking:session)] [ms (completion:session-matches s)])
    (map (lambda (k)
           (let ([m (completion:matches-ref ms k)])
             (cons (completion:text s m) (completion:annotation s m))))
         (iota (completion:matches-count ms)))))

(define (texts) (map car (rows)))

(keys:bind! keys:global "C-c a s" acp-picker:start)
(keys:bind! keys:global "C-c a R" acp-picker:resume)
(keys:bind! keys:global "C-c a m" acp-picker:select-mode)
(keys:bind! keys:global "C-c a c" acp-picker:run-command)

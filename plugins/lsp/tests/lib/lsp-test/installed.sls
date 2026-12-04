#!tuna
(import (processes) (test-runner))

;; A server is not Tuna's to ship, so a machine missing one skips the file,
;; which the run counts apart from a pass.
(define (require-programs! programs)
  (let ([missing (filter (lambda (program) (not (processes:program-path program))) programs)])
    (unless (null? missing)
      (test-runner:skip-file (format "~{~a~^, ~} not installed" missing)))))

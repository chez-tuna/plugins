(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (buffers) (views) (layout)
        (modes) (options) (echo-area) (minibuffer) (completion) (command-picker))

(define a (proced-test:start-sleep!))

(proced-test:only-ours!)

(test "a killed list's buffer is collected, whether or not a view drew it"
  (proced-test:open!)
  (proced-test:wait-for-rows 1)
  (let ([shown (weak-cons (proced-test:buffer) '())]
        [unshown (let ([b (buffers:make "*Proced unshown*" "")])
                   (modes:set-major-mode proced:mode b)
                   (weak-cons b '()))])
    (test-user:press! "q")
    (buffers:kill! (car shown))
    (buffers:kill! (car unshown))
    (test-user:settle)
    (test-runner:wait-until
      (lambda ()
        (test-runner:collect-garbage)
        (and (bwp-object? (car shown)) (bwp-object? (car unshown)))))))

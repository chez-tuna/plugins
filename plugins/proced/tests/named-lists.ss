(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (buffers) (document)
        (views) (layout) (modes) (options) (echo-area) (minibuffer) (completion) (command-picker))

(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 2)))

(proced-test:only-ours!)

(proced-test:open!)
(proced-test:wait-for-rows 2)

(define other (proced:make-list "*Other processes*"))

(define (rows-of b)
  (let ([doc (buffers:document b)])
    (- (document:line doc (document:length doc)) 1)))

(test "proced:make-list makes a list in the buffer named, in proced's mode, which shows the rows when drawn"
  (check (eq? proced:mode (modes:major-mode other)))
  (check (buffers:read-only? other))
  (layout:display-buffer other)
  (test-runner:wait-until (lambda () (= 2 (rows-of other)))))

(test "a list's format is its own: setting it in one list leaves *Proced*'s"
  (call-as-owner '(repl) (lambda () (buffers:with-buffer other (options:set-local! proced:format (list proced:pid proced:args)))))
  (check-equal? (list proced:pid proced:args) (buffers:with-buffer other (proced:format)))
  (check-equal? (proced:format) (buffers:with-buffer (proced-test:buffer) (proced:format))))

(test "a name already taken is refused"
  (check-raises assertion-violation? (proced:make-list "*Other processes*")))

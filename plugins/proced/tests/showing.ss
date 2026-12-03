(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (processes)
        (buffers) (document) (views) (layout) (layout-split) (modes) (options) (echo-area) (minibuffer) (completion)
        (command-picker) (status-line) (header-line))

(define a (proced-test:start-sleep!))
(define b (proced-test:start-sleep!))

(proced-test:only-ours!)

(define (shown-pids) (proced-test:pids))

(test "nothing is read for proced while no proced buffer is drawn"
  (check-equal? #f (proced-test:buffer))
  (check-equal? '() (sampler:wants system-processes:source)))

(test "M-x proced shows *Proced* through the display rules, selects it, and says how to quit and get help"
  (let ([before (layout:selected-view)])
    (proced-test:open!)
    (check (proced-test:buffer))
    (check (eq? (proced-test:buffer) (views:buffer (layout:selected-view))))
    (check (eq? proced:mode (modes:major-mode (proced-test:buffer))))
    (check-equal? "Type q to quit, ? for the menu" (proced-test:message))))

(test "a drawn list wants the rows every proced:interval seconds, and its first reading fills it, point on the first row's Args cell"
  (proced-test:wait-for-rows 2)
  (check-equal? (list (cons '(proced) 2)) (sampler:wants system-processes:source))
  (check-equal? (list (processes:pid a) (processes:pid b)) (list-sort < (shown-pids)))
  (let ([header (proced-test:header-text)] [line (car (proced-test:lines))])
    (check-equal? "  User" (substring header 0 6))
    (check-equal? (proced-test:point-line-column) (list 1 (- (string-length line) (string-length "sleep 600"))))))

(test "the lighter names the filter and the sort, as Emacs's mode-name: Proced: ours by -%CPU"
  (check-equal? "Proced: ours by -%CPU" (buffers:with-buffer (proced-test:buffer) (modes:mode-name))))

(test "the rows do not wrap; the buffer refuses an edit, as it is read-only"
  (check-equal? #f (buffers:with-buffer (proced-test:buffer) (views:wrap-lines)))
  (check (buffers:read-only? (proced-test:buffer)))
  (check-raises buffers:refused? (buffers:replace! (proced-test:buffer) 1 1 "x"))
  (let ([text (proced-test:lines)])
    (test-runner:reports-during (lambda () (test-user:press! "C-o")))
    (check-equal? text (proced-test:lines))))

(test "a drawn list takes a reading every interval"
  (let ([before (proced-test:rewrites)])
    (proced-test:wait-for-rewrite)
    (proced-test:wait-for-rewrite)
    (check (>= (proced-test:rewrites) (+ before 2)))))

(test "q buries the list; no client draws it, so its want is taken back and nothing is read for it"
  (test-user:press! "q")
  (test-user:settle)
  (test-user:settle)
  (check (not (eq? (proced-test:buffer) (views:buffer (layout:selected-view)))))
  (test-runner:wait-until (lambda () (null? (sampler:wants system-processes:source))))
  (check-equal? #f (sampler:interval system-processes:source)))

(test "with a prefix argument M-x proced shows the list without selecting it, and says nothing"
  (let ([before (layout:selected-view)])
    (echo-area:message! "")
    (test-user:press! "C-u M-x")
    (test-user:type! "proced:show")
    (test-user:press! "RET")
    (test-user:settle)
    (check (eq? before (layout:selected-view)))
    (check (exists (lambda (v) (eq? (views:buffer v) (proced-test:buffer))) (layout:views)))
    (check-equal? "" (or (proced-test:message) ""))
    (proced-test:wait-for-rows 2)))

(test "two proced buffers, one drawn: one want, and only the drawn one is rewritten"
  (let* ([other (buffers:make "*Proced other*" "")])
    (modes:set-major-mode proced:mode other)
    (check-equal? 1 (length (sampler:wants system-processes:source)))
    (let ([text (buffers:text-between (buffers:document other) 0 (document:length (buffers:document other)))])
      (proced-test:wait-for-rewrite)
      (check-equal? text (buffers:text-between (buffers:document other) 0 (document:length (buffers:document other)))))
    (buffers:kill! other)))

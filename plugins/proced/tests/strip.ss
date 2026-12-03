(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (processes)
        (buffers) (document) (views) (layout) (modes) (options) (keys) (echo-area) (minibuffer) (completion)
        (command-picker))

(define a (proced-test:start-sleep!))
(define b (proced-test:start-sleep!))

(proced-test:only-ours!)

(options:set! proced:sort (list proced:pid) proced:descending? #f proced:interval 0.5 proced:auto-update? #f)

(proced-test:open!)
(proced-test:wait-for-rows 2)

(define list-buffer (proced-test:buffer))

(proced-test:set-local! proced:detail-strip? #t)

(define (list-view) (find (lambda (v) (eq? (views:buffer v) list-buffer)) (layout:views)))

(define (strip-views)
  (filter (lambda (v) (and (views:buffer v) (eq? proced:process-mode (modes:major-mode (views:buffer v))))) (layout:views)))

(define (goto-pid! pid)
  (views:set-point! (list-view) (proced-test:cell-position (proced-test:line-of-pid pid) 'proced:args))
  (test-user:settle))

(test "i in a list whose strip is on opens the strip above the list on the row's process; the list keeps point and selection"
  (layout:select! (list-view))
  (goto-pid! (processes:pid a))
  (let ([point (views:point (list-view))])
    (test-user:press! "i")
    (check-equal? 1 (length (strip-views)))
    (check (eq? (buffers:find (format "*Process: ~a*" (processes:pid a))) (views:buffer (car (strip-views)))))
    (check (eq? (list-view) (layout:selected-view)))
    (check-equal? point (views:point (list-view)))))

(test "the strip is drawn as a strip, the charts side by side with their keys"
  (test-user:settle)
  (check (pair? (test-user:elements (test-user:screen) "proced-strip"))))

(test "i on another row retargets the strip; i on the same row closes it"
  (goto-pid! (processes:pid b))
  (test-user:press! "i")
  (check-equal? 1 (length (strip-views)))
  (check (eq? (buffers:find (format "*Process: ~a*" (processes:pid b))) (views:buffer (car (strip-views)))))
  (test-user:press! "i")
  (check-equal? '() (strip-views))
  (check (eq? (list-view) (layout:selected-view))))

(test "q in the strip closes the strip only"
  (goto-pid! (processes:pid a))
  (test-user:press! "i")
  (layout:select! (car (strip-views)))
  (test-user:press! "q")
  (check-equal? '() (strip-views))
  (check (list-view)))

(test "^ in the strip retargets it to the parent; in the list, it puts point on the strip's process"
  (layout:select! (list-view))
  (goto-pid! (processes:pid a))
  (test-user:press! "i")
  (goto-pid! (processes:pid b))
  (test-user:press! "^")
  (test-runner:wait-until
    (lambda () (let ([row (proced-test:row-at-line (document:line (buffers:document list-buffer) (views:point (list-view))))])
                 (and row (= (processes:pid a) (system-processes:row-pid row))))))
  (layout:select! (car (strip-views)))
  (test-user:press! "^")
  (check (eq? (buffers:find (format "*Process: ~a*" (get-process-id))) (views:buffer (car (strip-views)))))
  (test-user:press! "q"))

(test "proced:close-strip! closes the strip above a list's views"
  (layout:select! (list-view))
  (goto-pid! (processes:pid a))
  (test-user:press! "i")
  (proced:close-strip! list-buffer)
  (check-equal? '() (strip-views)))

(test "a list without the strip shows the process buffer through the display rules, selected"
  (proced-test:set-local! proced:detail-strip? #f)
  (layout:select! (list-view))
  (goto-pid! (processes:pid a))
  (test-user:press! "i")
  (check (eq? (buffers:find (format "*Process: ~a*" (processes:pid a))) (views:buffer (layout:selected-view))))
  (check-equal? '() (test-user:elements (test-user:screen) "proced-strip")))

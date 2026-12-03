(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (buffers) (document)
        (views) (layout) (modes) (options) (keys) (transient) (echo-area) (minibuffer) (completion) (command-picker))

(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 2)))

(proced-test:only-ours!)

(proced-test:open!)
(proced-test:wait-for-rows 2)

(define (screen-groups)
  (test-user:settle)
  (map (lambda (g)
         (list (let ([h (test-user:elements g "transient-heading")]) (and (pair? h) (test-user:element-text (car h))))
               (length (test-user:elements g "transient-entry"))))
       (test-user:elements (test-user:screen) "transient-group")))

(test "? shows proced:menu: Mark, Filter, Sort, Tree, Signals, Detail and Format, none over 12 entries"
  (test-user:press! "?")
  (let ([groups (screen-groups)])
    (check-equal? '("Mark" "Filter" "Sort" "Tree" "Signals" "Detail" "Format") (map car groups))
    (check (for-all (lambda (g) (<= 1 (cadr g) 12)) groups)))
  (test-user:press! "C-g")
  (check-equal? '() (screen-groups)))

(test "h and <f1> show it too, and a key in it runs its command on the list"
  (for-each
    (lambda (key)
      (test-user:press! key)
      (check (pair? (screen-groups)))
      (test-user:press! "C-g"))
    '("h" "<f1>"))
  (let ([before (buffers:with-buffer (proced-test:buffer) (proced:descending?))])
    (test-user:press! "?")
    (test-user:press! "I")
    (check-equal? '() (screen-groups))
    (check-equal? (not before) (buffers:with-buffer (proced-test:buffer) (proced:descending?)))))

(test "the function keys of htop: <f5> tree, <f9> signal, <f7> and <f8> renice"
  (check-equal? (list proced:toggle-tree proced:send-signal proced:renice proced:renice)
    (map (lambda (k) (keys:lookup-in (list proced:keymap) k)) '("<f5>" "<f9>" "<f7>" "<f8>"))))

(import (tuna) (test) (test-user) (web) (hooks) (options) (tables) (timers) (keys) (layout) (which-key) (which-key-test))

(keys:bind! keys:global "C-c w z" which-key-test:honk)

(define (owners procedure) (map car (definition-changes procedure)))

(define (wrapper client)
  (let ([found (test-user:elements (test-user:screen client) "which-key-screen")])
    (and (= 1 (length found)) (car found))))

(test "the plugin advises keys:press! and layout:screen"
  (let ([self '(which-key)])
    (check (member self (owners keys:press!)))
    (check (member self (owners layout:screen)))))

(test "the screen is the layout's and, while the popup shows, the popup after it, in one div.which-key-screen"
  (options:set! which-key:delay 0)
  (test-user:settle)
  (let ([w (wrapper (test-user:client))])
    (check-equal? 1 (length (test-user:elements w "layout-screen")))
    (check-equal? '() (test-user:elements w "which-key")))
  (test-user:press! "C-c w")
  (let* ([w (wrapper (test-user:client))] [children (filter pair? (cdr (cdr w)))])
    (check-equal? '("layout-screen" "which-key")
                  (map (lambda (e) (test-user:element-attribute e "class")) children)))
  (test-user:press! "z")
  (options:set! which-key:delay 0.5))

(test "a client web removes takes its timer with it"
  (let ([other (test-user:open-client)])
    (test-user:press! other "C-c")
    (let ([before (length (timers:live))])
      (web:close-client! other)
      (test-user:settle)
      (check-equal? 1 (- before (length (timers:live)))))))


(import (tuna) (test) (test-runner) (test-user) (web) (keys))

(define phone (test-user:client))

(test "keys:press! keeps, for each client, the device keys:input-device names for the press, or #f"
  (check-equal? #f (keys:last-input-device phone))
  (test-runner:reports-during (lambda () (parameterize ([keys:input-device 'on-screen-keyboard]) (keys:press! phone "a"))))
  (check-equal? 'on-screen-keyboard (keys:last-input-device phone))
  (test-runner:reports-during (lambda () (keys:press! phone "b")))
  (check-equal? #f (keys:last-input-device phone)))

(test "keys:input-device takes a symbol or #f"
  (check-equal? '("not a symbol or #f")
    (map condition-message (list (guard (c [#t c]) (parameterize ([keys:input-device "keyboard"]) #t))))))

(test "keys:on-screen-keyboard takes editable, always or a procedure of a view"
  (check-equal? 'editable (keys:on-screen-keyboard)))

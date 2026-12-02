(import (tuna) (test) (test-runner) (test-user) (layout) (keys) (commands) (web) (haml) (tables))

(define phone (test-user:client))

(define (page-children client)
  (let ([page (car (test-user:elements (test-user:screen client) "layout-page"))])
    (filter (lambda (e) (and (pair? e) (symbol? (car e)) (not (eq? (car e) '\x40;))))
            (cddr page))))

(define (classes elements) (map (lambda (e) (test-user:element-attribute e "class")) elements))

(test "every client's screen is drawn in a page column, in the screen's box, with nothing below it while layout:below-screen is empty"
  (test-user:settle)
  (check-equal? '("layout-page-screen") (classes (page-children phone)))
  (check (pair? (test-user:elements (car (page-children phone)) "layout-screen"))))

(test "each entry of layout:below-screen draws below the screen for each client, in the order first set, and #f draws nothing"
  (let ([other (test-user:open-client)])
    (tables:set! layout:below-screen 'second (lambda (client) (and (eq? client phone) (haml (:div.second)))))
    (tables:set! layout:below-screen 'first (lambda (client) (haml (:div.first))))
    (test-user:settle)
    (check-equal? '("layout-page-screen" "second" "first") (classes (page-children phone)))
    (check-equal? '("layout-page-screen" "first") (classes (page-children other)))
    (tables:remove! layout:below-screen 'second)
    (tables:remove! layout:below-screen 'first)
    (test-user:settle)))

(test "an entry that raises is reported once and left out, while the screen and the other entries draw"
  (tables:set! layout:below-screen 'broken (lambda (client) (error 'broken "it broke")))
  (tables:set! layout:below-screen 'fine (lambda (client) (haml (:div.fine))))
  (check-equal? '("it broke")
    (map condition-message (test-runner:reports-during (lambda () (test-user:settle) (test-user:settle)))))
  (check-equal? '("layout-page-screen" "fine") (classes (page-children phone)))
  (tables:remove! layout:below-screen 'broken)
  (tables:remove! layout:below-screen 'fine)
  (test-user:settle))

(test "the error screen layout draws when its screen raises keeps what is drawn below it, so a device can still type"
  (tables:set! layout:below-screen 'fine (lambda (client) (haml (:div.fine))))
  (let ([fail (lambda (screen client) (error 'test "no screen"))])
    (advice-add! layout:screen fail)
    (test-runner:reports-during (lambda () (test-user:settle)))
    (check-equal? '("layout-page-screen" "fine") (classes (page-children phone)))
    (check (pair? (test-user:elements (car (page-children phone)) "layout-error")))
    (advice-remove! layout:screen fail))
  (tables:remove! layout:below-screen 'fine)
  (test-user:settle))

(define pressed '())

(commands:define-command (note-press) "Notes the keys that ran it." (set! pressed (cons (keys:command-keys) pressed)))

(keys:bind! keys:global "C-c n" note-press)

(test "layout:press-key! types a key for a client as a key item does, in the selected view, and refuses what is not one key"
  (layout:press-key! phone "C-c")
  (layout:press-key! phone "n")
  (check-equal? '("C-c n") pressed)
  (check-equal? '("not one key")
    (map condition-message (list (guard (c [#t c]) (layout:press-key! phone "C-c n"))))))

(test "a key item from a hardware keyboard presses its key as from the keyboard device, and one an element sends as from the mouse"
  (test-runner:reports-during
    (lambda ()
      (web:post-input! phone (list (cons "type" "key") (cons "key" "a") (cons "code" "KeyA") (cons "modifiers" '#())))
      (test-user:settle)))
  (check-equal? 'keyboard (keys:last-input-device phone))
  (test-runner:reports-during (lambda () (test-user:press! phone "b")))
  (check-equal? 'mouse (keys:last-input-device phone)))

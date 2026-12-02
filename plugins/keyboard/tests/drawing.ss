(import (tuna) (test) (test-runner) (test-user) (web) (keys) (options) (tables) (buffers) (views) (layout)
        (keyboard) (keyboard-us) (keyboard-test))

(define phone (test-user:client))

(keyboard-test:device! phone #t #f 'null)
(keyboard-test:typed!)
(test-user:show! "some text| here")

(define (ids client) (map (lambda (e) (test-user:element-attribute e "id")) (keyboard-test:keys-drawn client)))

(test "each key is a button with a stable id from its row or layer and index, which the morph keeps the pressed mark on"
  (let ([q (keyboard-test:key-element phone "q")] [esc (keyboard-test:key-element phone "Escape")])
    (check-equal? '("keyboard-layer-letters-0-0" "button" "-1" "data-pressed")
      (map (lambda (a) (test-user:element-attribute q a)) '("id" "type" "tabindex" "data-preserve-attr")))
    (check-equal? "keyboard-row-keyboard:extra-0" (test-user:element-attribute esc "id"))))

(test "only the shown layer is drawn, and each key carries its width in key widths"
  (check-equal? '("keyboard-layer-letters") (map (lambda (e) (test-user:element-attribute e "id"))
                                                  (test-user:elements (keyboard-test:board phone) "keyboard-layer")))
  (check-equal? "--keyboard-key-width:4.0" (keyboard-test:attribute phone "Space" "style"))
  (check-equal? "--keyboard-key-width:1.0" (keyboard-test:attribute phone "q" "style")))

(test "a character key carries its label as text for the preview; a named key has no preview and draws as a function key"
  (check-equal? '("q" "keyboard-key") (list (keyboard-test:attribute phone "q" "data-keyboard-label")
                                            (keyboard-test:attribute phone "q" "class")))
  (check-equal? '(#f "keyboard-key keyboard-function-key")
                (list (keyboard-test:attribute phone "Delete" "data-keyboard-label")
                      (keyboard-test:attribute phone "Delete" "class")))
  (check-equal? '("" #f) (list (keyboard-test:attribute phone "Delete" "data-keyboard-repeats")
                               (keyboard-test:attribute phone "q" "data-keyboard-repeats"))))

(test "a modifier names its state in its accessible name"
  (keyboard-test:tap! phone "Control" 0)
  (check-equal? "Control, latched" (keyboard-test:attribute phone "Control" "aria-label"))
  (keyboard-test:tap! phone "Control" 100))

(keyboard:define-row scratch-row
  (show (lambda (view) (and (equal? (buffers:name (views:buffer view)) "*kb-test*") (list "C-c" "C-d")))))

(test "a row whose show procedure gives keys is drawn while it does, and a latched Ctrl stays on Ctrl when it appears"
  (tables:set! keyboard:rows scratch-row (keyboard:above 5))
  (keyboard-test:tap! phone "Control" 0)
  (let ([b (buffers:make (buffers:free-name "*kb-test*") "xyz")])
    (test-user:show! "|")
    (check-equal? #f (member (format "keyboard-row-~a-0" scratch-row) (ids phone)))
    (views:set-buffer! (layout:selected-view) b)
    (test-user:settle)
    (check-equal? (format "keyboard-row-~a-0" scratch-row) (car (ids phone)))
    (check-equal? "latched" (keyboard-test:attribute phone "Control" "data-keyboard-modifier"))
    (check-equal? '(#f #f) (map (lambda (n) (keyboard-test:attribute phone n "data-keyboard-modifier")) '("C-c" "C-d")))
    (keyboard-test:tap! phone "C-d" 100)
    (check-equal? '("C-d") (keyboard-test:typed!))
    (tables:remove! keyboard:rows scratch-row)
    (test-user:settle)))

(keyboard:define-row broken-row (show (lambda (view) (error 'broken-row "it broke"))))

(test "a row whose show procedure raises is reported once and left out, and the other rows still type"
  (tables:set! keyboard:rows broken-row (keyboard:above 20))
  (check-equal? '("it broke") (map condition-message (test-runner:reports-during (lambda () (test-user:settle) (test-user:settle)))))
  (keyboard-test:tap! phone "Escape" 0)
  (check-equal? '("ESC") (keyboard-test:typed!))
  (tables:remove! keyboard:rows broken-row)
  (test-user:settle))

(keyboard:define-layout digits
  (numbers ("1" "2" "3") ("4" "5" "6") ("7" "8" "9")))

(test "keyboard:layout is read in the selected view's buffer, so a buffer sets its own layout"
  (let ([b (buffers:make (buffers:free-name "*numbers*") "")])
    (buffers:with-buffer b (options:set-local! keyboard:layout digits))
    (views:set-buffer! (layout:selected-view) b)
    (test-user:settle)
    (check-equal? "keyboard-layer-numbers-0-0" (keyboard-test:key-id phone "1"))
    (keyboard-test:tap! phone "9" 0)
    (check-equal? '("9") (keyboard-test:typed!))
    (test-user:show! "|")
    (test-user:settle)
    (check-equal? "keyboard-layer-letters-0-0" (keyboard-test:key-id phone "q"))))

(test "keyboard:key-looks gives keys a look, drawn as data-keyboard-look"
  (tables:set! keyboard:key-looks 'vowels (lambda (client k) (and (member (keyboard:key-name k) '("a" "e")) 'vowel)))
  (test-user:settle)
  (check-equal? '("vowel" #f) (list (keyboard-test:attribute phone "a" "data-keyboard-look")
                                    (keyboard-test:attribute phone "q" "data-keyboard-look")))
  (tables:remove! keyboard:key-looks 'vowels)
  (test-user:settle))

(test "keyboard:key checks what it is given when it is made"
  (check-equal? '("not one key's name" "not a modifier" "not a positive exact width")
    (map condition-message
         (list (guard (c [#t c]) (keyboard:key "C-x C-s"))
               (guard (c [#t c]) (keyboard:key (modifier hyper)))
               (guard (c [#t c]) (keyboard:key "a" (width 0)))))))

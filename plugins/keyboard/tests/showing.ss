(import (tuna) (test) (test-runner) (test-user) (web) (keys) (commands) (options) (buffers) (views) (layout)
        (minibuffer) (command-picker) (timers) (keyboard) (keyboard-us) (keyboard-test))

(buffers:make "*scratch*" "")

(define phone (test-user:client))

(keyboard-test:device! phone #t #f 'null)
(keyboard-test:typed!)

(test "a device that only has a coarse pointer uses the keyboard, shown below the screen at first"
  (check (keyboard-test:shown? phone))
  (check-equal? '("layout-page-screen" "keyboard")
    (map (lambda (e) (test-user:element-attribute e "class"))
         (filter (lambda (e) (member (test-user:element-attribute e "class") '("layout-page-screen" "keyboard")))
                 (test-user:elements-with (car (test-user:elements (test-user:screen phone) "layout-page")) "class")))))

(test "the Hide key hides the keyboard and draws the handle, whose tap shows it again"
  (keyboard-test:tap! phone "Hide keyboard" 0)
  (check-equal? #f (keyboard-test:shown? phone))
  (check (keyboard:uses? phone))
  (keyboard-test:tap! phone "keyboard-handle" 100)
  (check (keyboard-test:shown? phone)))

(test "a swipe down that starts on the extra row hides the keyboard and types nothing"
  (keyboard-test:down! phone 1 "Escape" 0)
  (keyboard-test:move! phone 1 "q" 30)
  (check (keyboard-test:shown? phone))
  (keyboard-test:move! phone 1 "a" 60)
  (check-equal? #f (keyboard-test:shown? phone))
  (keyboard-test:up! phone 1 "keyboard-handle" 90)
  (check-equal? '() (keyboard-test:typed!))
  (keyboard:show! phone)
  (test-user:settle))

(test "a slide down from a letter is no swipe that hides: it types the key it lifts from"
  (keyboard-test:down! phone 1 "q" 0)
  (keyboard-test:move! phone 1 "a" 30)
  (keyboard-test:move! phone 1 "z" 60)
  (keyboard-test:up! phone 1 "z" 90)
  (check (keyboard-test:shown? phone))
  (check-equal? '("z") (keyboard-test:typed!)))

(test "a hardware key from the device hides the keyboard and keeps the device's setting"
  (keyboard-test:press-hardware! phone "a" "KeyA")
  (check-equal? '(#f #t keyboard) (list (keyboard-test:shown? phone) (keyboard:uses? phone) (keys:last-input-device phone)))
  (keyboard:show! phone)
  (test-user:settle))

(define (prompt-ended?) (not (minibuffer:current-prompt)))

(define (quit-prompt!) (test-runner:reports-during (lambda () (test-user:press! phone "C-g"))))

(test "a prompt started by a tap shows a hidden keyboard, and its end hides it again after 0.1 s"
  (keyboard:hide! phone)
  (test-user:press! phone "M-x")
  (check (keyboard-test:shown? phone))
  (quit-prompt!)
  (check (prompt-ended?))
  (check (keyboard-test:shown? phone))
  (timers:sleep 0.2)
  (test-user:settle)
  (check-equal? #f (keyboard-test:shown? phone)))

(test "a prompt that follows another at once keeps the keyboard up"
  (keyboard:hide! phone)
  (test-user:press! phone "M-x")
  (quit-prompt!)
  (test-user:press! phone "M-x")
  (timers:sleep 0.2)
  (test-user:settle)
  (check (keyboard-test:shown? phone))
  (quit-prompt!)
  (timers:sleep 0.2)
  (test-user:settle)
  (check-equal? #f (keyboard-test:shown? phone)))

(test "a keyboard shown before a prompt stays after it: M-x, a command and RET all typed on the keyboard"
  (keyboard:show! phone)
  (keyboard-test:tap! phone "Meta" 0)
  (keyboard-test:tap! phone "x" 100)
  (check (minibuffer:current-prompt))
  (for-each (lambda (c t) (keyboard-test:tap! phone (string c) t)) (string->list "editing") (map (lambda (i) (+ 200 (* 100 i))) (iota 7)))
  (keyboard-test:tap! phone "Symbols" 1000)
  (keyboard-test:tap! phone ":" 1100)
  (keyboard-test:tap! phone "Letters" 1200)
  (for-each (lambda (c t) (keyboard-test:tap! phone (string c) t)) (string->list "newline") (map (lambda (i) (+ 1300 (* 100 i))) (iota 7)))
  (keyboard-test:tap! phone "Return" 2100)
  (check (prompt-ended?))
  (timers:sleep 0.2)
  (test-user:settle)
  (check (keyboard-test:shown? phone))
  (keyboard-test:typed!))

(test "a prompt started from a hardware keyboard does not show the keyboard"
  (keyboard:hide! phone)
  (web:post-input! phone (list (cons "type" "key") (cons "key" "x") (cons "code" "KeyX") (cons "modifiers" '#("alt"))))
  (test-user:settle)
  (check (minibuffer:current-prompt))
  (check-equal? #f (keyboard-test:shown? phone))
  (quit-prompt!))

(test "a tap that moves point into text that takes typing shows the keyboard; in a read-only buffer it does not"
  (keyboard:hide! phone)
  (test-user:show! "hello |world")
  (test-user:settle)
  (let ([v (layout:selected-view)])
    (test-user:click! phone v 2 "<mouse-1>")
    (check (keyboard-test:shown? phone))
    (keyboard:hide! phone)
    (buffers:set-read-only! (views:buffer v) #t)
    (test-user:click! phone v 3 "<mouse-1>")
    (check-equal? #f (keyboard-test:shown? phone))
    (buffers:with-buffer (views:buffer v) (options:set-local! keys:on-screen-keyboard 'always))
    (test-user:click! phone v 4 "<mouse-1>")
    (check (keyboard-test:shown? phone))))

(test "keyboard:toggle-device turns the keyboard off for the device that ran it, which is asked to keep the choice"
  (test-user:take-page-calls! phone)
  (keys:run-as-input phone keyboard:toggle-device)
  (test-user:settle)
  (check-equal? '(#f #f) (list (keyboard:uses? phone) (keyboard-test:board phone)))
  (check-equal? '(("keyboard-choose" . #f))
                (filter (lambda (c) (equal? (car c) "keyboard-choose")) (test-user:take-page-calls! phone)))
  (keyboard-test:device! phone #t #f #f)
  (check-equal? #f (keyboard-test:board phone))
  (keyboard-test:device! phone #t #f #t)
  (check (keyboard-test:shown? phone)))

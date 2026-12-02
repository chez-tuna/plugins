(import (tuna) (test) (test-user) (options) (keyboard) (keyboard-us) (keyboard-test))

(define phone (test-user:client))

(keyboard-test:device! phone #t #f 'null)

(define (labels) (filter values (map (lambda (e) (test-user:element-attribute e "data-keyboard-label")) (keyboard-test:keys-drawn phone))))

(test "the plugin sets keyboard:layout to its layout"
  (check-equal? keyboard-us:us (keyboard:layout)))

(test "its three layers type every printable ASCII character but the capitals, which Shift gives"
  (let* ([letters (labels)]
         [symbols (begin (keyboard-test:tap! phone "Symbols" 0) (labels))]
         [more (begin (keyboard-test:tap! phone "More symbols" 100) (labels))]
         [all (append letters symbols more)])
    (keyboard-test:tap! phone "Letters" 200)
    (check-equal? '()
      (filter (lambda (c) (not (member (string c) all)))
              (filter (lambda (c) (not (char-upper-case? c)))
                      (map (lambda (i) (integer->char (+ i 33))) (iota 94)))))))

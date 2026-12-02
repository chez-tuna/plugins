(import (tuna) (test) (test-runner) (test-browser) (test-user) (cdp) (cdp page) (design-tokens) (layout) (timers) (which-key) (options)
        (keyboard) (keyboard-us))

(options:set! which-key:delay 0)

(define page (test-browser:open (page-options [width 390] [height 844] [color-scheme (color-scheme light)])))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (one selector) (car (query selector)))

(define (attribute e name) (test-browser:call (lambda () (element-attribute e name))))

(define (box e) (test-browser:call (lambda () (element-box e))))

(define (bottom r) (+ (rectangle-y r) (rectangle-height r)))

(define (key name)
  (or (find (lambda (e) (or (equal? name (attribute e "aria-label"))
                            (and (not (attribute e "aria-label"))
                                 (equal? name (test-browser:call (lambda () (element-text e)))))))
            (query ".keyboard-key"))
      (errorf 'key "no key ~s" name)))

(define (displayed? selector) (not (equal? "none" (test-browser:call (lambda () (element-style (one selector) "display"))))))

(define (centre e) (let ([r (box e)]) (make-point (+ (rectangle-x r) (/ (rectangle-width r) 2)) (+ (rectangle-y r) (/ (rectangle-height r) 2)))))

(define (tap name) (test-browser:tap! page (key name)))

(define (fresh-text!)
  (test-user:show! (string-append (make-string 30 #\a) " |" (make-string 30 #\b)))
  (test-browser:wait-for-applied page))

;; The keys slide in when shown, and a touch lands where they rest.
(define (show-by-handle!)
  (test-browser:tap! page (one ".keyboard-handle"))
  (timers:sleep 0.3))

(define (motion-media reduce?)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (vector (list (cons "name" "prefers-reduced-motion")
                                             (cons "value" (if reduce? "reduce" "no-preference")))))))))
  (test-browser:wait-for-applied page))

(test "a page without touch draws no keyboard; with touch alone, the keyboard shows below the screen, which keeps the rest of the page"
  (check-equal? '() (query ".keyboard"))
  (test-browser:emulate-touch! page)
  (timers:sleep 0.3)
  (check (keyboard:uses? (test-browser:client page)))
  (let ([screen (box (one ".layout-page-screen"))] [board (box (one ".keyboard"))])
    (check (> (rectangle-height board) 200))
    (check-equal? (rectangle-y board) (bottom screen))
    (check-equal? 844 (round (bottom board)))))

(test "a tap types its key, and the key is lit while the finger is down"
  (fresh-text!)
  (test-browser:touch-down! page 1 (centre (key "q")))
  (check-equal? "" (attribute (key "q") "data-pressed"))
  (test-browser:touch-up! page 1)
  (check-equal? #f (attribute (key "q") "data-pressed"))
  (check-equal? (string-append (make-string 30 #\a) " q|" (make-string 30 #\b)) (test-user:text)))

(test "a finger that slides to a neighbour moves the light with it and types the key it lifts from"
  (fresh-text!)
  (test-browser:touch-down! page 1 (centre (key "q")))
  (test-browser:touch-move! page 1 (centre (key "w")))
  (check-equal? '(#f "") (list (attribute (key "q") "data-pressed") (attribute (key "w") "data-pressed")))
  (test-browser:touch-up! page 1)
  (check-equal? (string-append (make-string 30 #\a) " w|" (make-string 30 #\b)) (test-user:text)))

(test "two thumbs rolled over type in the order pressed"
  (fresh-text!)
  (test-browser:touch-down! page 1 (centre (key "t")))
  (test-browser:touch-down! page 2 (centre (key "h")))
  (test-browser:touch-up! page 1)
  (test-browser:touch-up! page 2)
  (check-equal? (string-append (make-string 30 #\a) " th|" (make-string 30 #\b)) (test-user:text)))

(test "a tap on Ctrl latches it, drawn pressed, for the next key: Ctrl then f moves point"
  (fresh-text!)
  (tap "Control")
  (check-equal? '("true" "latched") (list (attribute (key "Control, latched") "aria-pressed")
                                         (attribute (key "Control, latched") "data-keyboard-modifier")))
  (tap "f")
  (check-equal? (string-append (make-string 30 #\a) " b|" (make-string 29 #\b)) (test-user:text))
  (check-equal? #f (attribute (key "Control") "data-keyboard-modifier")))

(test "Meta held past the long-press delay locks"
  (test-browser:touch-down! page 1 (centre (key "Meta")))
  (check-equal? "held" (attribute (key "Meta, held") "data-keyboard-modifier"))
  (timers:sleep 0.7)
  (test-browser:touch-up! page 1)
  (check-equal? "locked" (attribute (key "Meta, locked") "data-keyboard-modifier"))
  (tap "Meta, locked")
  (check-equal? #f (attribute (key "Meta") "data-keyboard-modifier")))

(test "?123 shows the symbols layer, whose keys type, and ABC goes back"
  (fresh-text!)
  (tap "Symbols")
  (check-equal? '("keyboard-layer-symbols") (map (lambda (e) (attribute e "id")) (query ".keyboard-layer")))
  (tap "5")
  (tap "Letters")
  (check-equal? '("keyboard-layer-letters") (map (lambda (e) (attribute e "id")) (query ".keyboard-layer")))
  (check-equal? (string-append (make-string 30 #\a) " 5|" (make-string 30 #\b)) (test-user:text)))

(test "a held Delete repeats while the finger stays, in step with its hold"
  (fresh-text!)
  (test-browser:touch-down! page 1 (centre (key "Delete")))
  (timers:sleep 1.0)
  (test-browser:touch-up! page 1)
  (timers:sleep 0.2)
  (test-browser:wait-for-applied page)
  (let ([deleted (- 61 (string-length (test-user:text)))])
    (check (<= 4 deleted 8))))

(test "which-key's panel and the echo area sit in the screen's box, above the keys"
  (tap "Control")
  (tap "x")
  (let ([panel (box (one ".which-key"))] [board (box (one ".keyboard"))])
    (check (<= (bottom panel) (+ 0.5 (rectangle-y board)))))
  (let ([echo (box (one ".echo-area-message"))] [board (box (one ".keyboard"))])
    (check (<= (bottom echo) (+ 0.5 (rectangle-y board)))))
  (test-runner:reports-during (lambda () (tap "Control") (tap "g"))))

(test "a key from a hardware keyboard hides the keyboard, and the device still uses it"
  (test-browser:press! page "C-f")
  (check-equal? #f (attribute (one ".keyboard") "data-shown"))
  (check (keyboard:uses? (test-browser:client page)))
  (show-by-handle!))

(test "under reduced motion, the Hide key gives the room back at once, and the handle shows the keyboard again"
  (motion-media #t)
  (tap "Hide keyboard")
  (check-equal? #f (attribute (one ".keyboard") "data-shown"))
  (check-equal? #f (displayed? ".keyboard-keys"))
  (let ([screen (box (one ".layout-page-screen"))] [handle (box (one ".keyboard-handle"))])
    (check (> (rectangle-height screen) 800))
    (check-equal? 844 (round (bottom handle))))
  (show-by-handle!)
  (check-equal? "" (attribute (one ".keyboard") "data-shown"))
  (motion-media #f))

(test "with motion, the keys slide out and then give the room back"
  (tap "Hide keyboard")
  (check (displayed? ".keyboard-keys"))
  (test-runner:wait-until (lambda () (not (displayed? ".keyboard-keys"))))
  (test-browser:tap! page (one ".keyboard-handle"))
  (test-runner:wait-until (lambda () (and (displayed? ".keyboard-keys") (> (rectangle-height (box (one ".keyboard-keys"))) 200))))
  (timers:sleep 0.3))

(test "a swipe down from the extra row hides the keyboard"
  (test-browser:touch-down! page 1 (centre (key "Escape")))
  (test-browser:touch-move! page 1 (centre (key "q")))
  (test-browser:touch-move! page 1 (centre (key "a")))
  (check-equal? #f (attribute (one ".keyboard") "data-shown"))
  (test-browser:touch-up! page 1)
  (show-by-handle!))

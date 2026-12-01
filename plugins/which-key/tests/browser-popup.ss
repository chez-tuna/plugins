(import (tuna) (test) (test-runner) (test-browser) (cdp page) (design-tokens) (options) (commands) (keys) (layout) (echo-area)
        (which-key) (which-key-test))

(options:set! which-key:delay 0)

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(define honks 0)

(commands:define-command (honk) "Counts a honk." (set! honks (+ honks 1)))

(keys:bind! keys:global "C-c w z" honk)
(keys:bind! keys:global "C-c w h" which-key-test:keymap)
(keys:bind! keys:global "C-c w <mouse-1>" honk)

(do ([i 0 (+ i 1)]) ((= i 600)) (keys:bind! keys:global (string-append "C-c m " (string (integer->char (+ 256 i)))) honk))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (style e property) (test-browser:call (lambda () (element-style e property))))

(define (box e) (test-browser:call (lambda () (element-box e))))

(define (entry-for key)
  (let loop ([es (query ".which-key-entry")] [ks (map (lambda (k) (test-browser:call (lambda () (element-text k)))) (query ".which-key-entry > kbd"))])
    (cond
      [(null? es) #f]
      [(equal? key (car ks)) (car es)]
      [else (loop (cdr es) (cdr ks))])))

(define (pending) (keys:pending (test-browser:client page)))

(define (header) (map (lambda (e) (test-browser:call (lambda () (element-text e)))) (query ".which-key-prefix")))

(define (open-popup! keys)
  (test-browser:press! page keys)
  (check-equal? (list keys) (header)))

(test "a command's entry shows the pointer and lights under it, and a click on it runs the command and the popup goes"
  (open-popup! "C-c w")
  (let ([z (entry-for "z")])
    (check-equal? "pointer" (style z "cursor"))
    (check-equal? "none" (style z "background-image"))
    (test-browser:call (lambda () (element-hover! z)))
    (check (not (equal? "none" (style z "background-image"))))
    (test-browser:click! page z))
  (check-equal? '(1 #f ()) (list honks (pending) (header))))

(test "a click on a prefix's entry types it, so the popup shows the keys after it"
  (open-popup! "C-c w")
  (test-browser:click! page (entry-for "h"))
  (check-equal? '("C-c w h" ("C-c w h")) (list (pending) (header)))
  (test-browser:press! page "s"))

(test "a mouse key's entry is no on-screen key and keeps the arrow"
  (open-popup! "C-c w")
  (let ([mouse (entry-for "<mouse-1>")])
    (check-equal? '(#f "default") (list (test-browser:call (lambda () (element-attribute mouse "data-key"))) (style mouse "cursor"))))
  (test-browser:press! page "z"))

(test "a popup taller than the page is the page's height, over the bottom of the screen and the echo area, and the wheel scrolls it"
  (echo-area:message! "Under the popup")
  (open-popup! "C-c m")
  (let* ([popup (car (query ".which-key"))] [r (box popup)] [echo (box (car (query ".echo-area-message")))]
         [last-entry (lambda () (rectangle-y (box (car (last-pair (query ".which-key-entry"))))))]
         [before (last-entry)])
    (check-equal? '(0 800 "auto") (list (rectangle-y r) (rectangle-height r) (style popup "overflow-y")))
    (check (<= (rectangle-y r) (rectangle-y echo)))
    (check (>= (+ (rectangle-y r) (rectangle-height r)) (+ (rectangle-y echo) (rectangle-height echo))))
    (check (> before 800))
    (test-browser:call (lambda () (page-wheel! page (make-point 600 400) 0 1000)))
    (test-runner:wait-until (lambda () (< (last-entry) before))))
  (check-equal? '("C-c m C-g is undefined")
                (map condition-message (test-runner:reports-during (lambda () (test-browser:press! page "C-g"))))))

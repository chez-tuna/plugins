(import (tuna) (test) (test-runner) (test-browser) (cdp page) (options) (commands) (keys) (layout) (buffers) (echo-area))

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(commands:define-command (nothing) "Does nothing." (void))

(keys:bind! keys:global "C-x n" nothing)

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (one selector) (car (query selector)))

(define (style e property) (test-browser:call (lambda () (element-style e property))))

(define (text e) (test-browser:call (lambda () (element-text e))))

(define (messages-shown?) (and (layout:find-view (buffers:find "*Messages*")) #t))

(define (hide-messages!)
  (let ([v (layout:find-view (buffers:find "*Messages*"))])
    (when v (layout:delete-part! (layout:view-node v))))
  (test-browser:wait-for-applied page))

(test "a message is clickable, shows the pointer, and a click on it shows *Messages*"
  (hide-messages!)
  (echo-area:message! "Hello")
  (test-browser:wait-for-applied page)
  (let ([message (one ".echo-area-message")])
    (check-equal? '("Hello" "clickable" "pointer")
                  (list (text message) (test-browser:call (lambda () (element-attribute (one ".view-lines:has(> .echo-area-message)") "data-click")))
                        (style message "cursor")))
    (test-browser:click! page message))
  (check (messages-shown?))
  (check-equal? "Hello" (echo-area:current-message)))

(test "a client's keys in progress are clickable as a message is, and a click on them shows *Messages* too"
  (hide-messages!)
  (options:set! echo-area:echo-keystrokes 0.1)
  (test-browser:press! page "C-x")
  (test-runner:wait-until (lambda () (equal? '("C-x-") (map text (query ".echo-area-echo")))))
  (test-browser:press! page "n")
  (let ([keys (one ".echo-area-message:has(> .echo-area-echo)[data-keymap~=\"clickable\"]")])
    (check-equal? '("C-x n" "pointer") (list (text keys) (style keys "cursor")))
    (test-browser:click! page keys))
  (check (messages-shown?))
  (options:unset! echo-area:echo-keystrokes))

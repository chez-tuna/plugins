(import (tuna) (test) (test-browser) (test-runner) (cdp page) (design-tokens) (modus) (commands) (keys) (transient))

(define rebase "true")

(transient:define-menu m "A menu of settings.")

(commands:define-command (show-m) "Shows m." (transient:show! m))

(keys:bind! keys:global "C-c v" show-m)

(transient:add! m "Configure main"
  (transient:variable "r" "branch.main.rebase" (lambda () rebase) '("true" "false" "merges") (lambda (v) (set! rebase v))
                      (lambda (question choices) "true") (lambda () "default:false")))

(define page (test-browser:open (page-options [width 1200] [height 900] [color-scheme (color-scheme light)])))

(define (first selector) (car (test-browser:call (lambda () (page-query page selector)))))

(define (style element name) (test-browser:call (lambda () (element-style element name))))

;; A stylesheet comes to the page as a link, which loads after the page
;; has applied the screen, so this waits until the menu is laid out by
;; transient's and the tokens and the theme's palette are in.
(define (wait-for-styles!)
  (test-runner:wait-until
    (lambda ()
      (and (equal? "flex" (style (first ".transient-menu") "display"))
           (style (first "html") "--modus-fg-main")
           (style (first "html") "--tuna-font-weight-semibold")
           #t))))

(test "a variable's value is drawn heavier than its other choices, which are dimmed; a value that is no choice is in the warning colour"
  (test-browser:press! page "C-c v")
  (wait-for-styles!)
  (let ([value (first ".transient-value")] [inactive (first ".transient-inactive")])
    (check (> (string->number (style value "font-weight")) (string->number (style inactive "font-weight"))))
    (check (not (equal? (style value "color") (style inactive "color")))))
  (set! rebase "preserve")
  (test-browser:press! page "r")
  (test-browser:wait-for-applied page)
  (check-equal? #f rebase)
  (set! rebase "preserve")
  (test-browser:press! page "C-g C-c v")
  (let ([warned (first ".transient-value[data-face=warning]")] [inactive (first ".transient-inactive")])
    (check (not (equal? (style warned "color") (style inactive "color")))))
  (test-browser:press! page "C-g"))

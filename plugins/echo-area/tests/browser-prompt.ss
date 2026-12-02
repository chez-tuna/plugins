(import (tuna) (test) (test-browser) (cdp page) (design-tokens) (faces) (tables) (keys) (layout) (echo-area) (buffers))

(buffers:make "*scratch*" "")

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(tables:define-table find-keymap)

(define (style selector property)
  (test-browser:call (lambda () (element-style (car (page-query page selector)) property))))

(define (text selector) (test-browser:call (lambda () (map element-text (page-query page selector)))))

(test "a prompt's words are bold in the interface font, while the text it shows, and ^X for a control character in it, are at the echo's weight in the code font, the ^X in its own colour"
  (let ([end (keys:push-keymap! (test-browser:client page) find-keymap (lambda (found command) (eq? found find-keymap)) void
                                (list "Find: " (cons #f "a\tb")))])
    (test-browser:wait-for-applied page)
    (let ([prompt ".echo-area-prompt"] [glyph ".echo-area-echo [data-face=\"escape-glyph\"]"] [echo ".echo-area-echo"])
      (check-equal? '(("Find: ") ("^I") ("Find: a^Ib")) (list (text prompt) (text glyph) (text echo)))
      (check-equal? "400" (style echo "font-weight"))
      (check (> (string->number (style prompt "font-weight")) 400))
      (check-equal? "400" (style glyph "font-weight"))
      (check-equal? (style ".layout-view.selected .view-lines" "font-family") (style echo "font-family"))
      (check (not (equal? (style echo "font-family") (style prompt "font-family"))))
      (check-equal? (style echo "font-family") (style glyph "font-family"))
      (check (not (equal? (style prompt "color") (style glyph "color"))))
      (check (not (equal? (style echo "color") (style glyph "color")))))
    (end)))

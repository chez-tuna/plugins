(import (tuna) (test) (test-runner) (test-browser) (cdp page) (layout) (buffers) (views))

(define page (test-browser:open (page-options [width 800] [height 500] [color-scheme (color-scheme light)])))

(define (collected? shown)
  (test-runner:wait-until
    (lambda ()
      (test-runner:collect-garbage)
      (bwp-object? (car shown)))))

(test "a killed buffer a page drew is collected when its view is left showing no buffer"
  (let ([first (buffers:make (buffers:free-name "first") "text\n")])
    (layout:switch-to-buffer first)
    (test-browser:wait-for-applied page)
    (buffers:kill! first)
    (test-browser:wait-for-applied page))
  (let ([shown (weak-cons (buffers:make (buffers:free-name "last") "text\n") '())])
    (layout:switch-to-buffer (car shown))
    (test-browser:wait-for-applied page)
    (buffers:kill! (car shown))
    (test-browser:wait-for-applied page)
    (check-equal? #f (views:buffer (layout:selected-view)))
    (collected? shown)))

(test "a killed buffer a connected page drew is collected, whether its view shows another buffer first or not"
  (let ([shown (weak-cons (buffers:make (buffers:free-name "drawn") "text\n") '())])
    (layout:switch-to-buffer (car shown))
    (test-browser:wait-for-applied page)
    (layout:switch-to-buffer (buffers:make (buffers:free-name "other") ""))
    (test-browser:wait-for-applied page)
    (buffers:kill! (car shown))
    (test-browser:wait-for-applied page)
    (collected? shown))
  (let ([shown (weak-cons (buffers:make (buffers:free-name "killed while shown") "text\n") '())])
    (layout:switch-to-buffer (car shown))
    (test-browser:wait-for-applied page)
    (buffers:kill! (car shown))
    (test-browser:wait-for-applied page)
    (collected? shown)))

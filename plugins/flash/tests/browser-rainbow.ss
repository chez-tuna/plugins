(import (tuna) (test) (test-browser) (cdp page) (keys) (layout) (editing) (design-tokens) (flash) (flash-test rainbow) (buffers))

(buffers:make "*scratch*" "")

(keys:bind! keys:global "C-c ;" flash:jump)

(define light (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))
(define dark (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme dark)])))

(test "with the rainbow on and no theme, ten labels take design-tokens' ten hues, each with text unlike it, in other colours in dark than in light"
  (flash-test/rainbow:check-rainbow! light dark))

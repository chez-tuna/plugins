#!tuna
(import (downloads))

(define twice
  (downloads:artifact "a" "1"
    [any (downloads:file "https://example.org/a" (make-string 64 #\0) 1 "a")]
    [any (downloads:file "https://example.org/b" (make-string 64 #\0) 1 "b")]))

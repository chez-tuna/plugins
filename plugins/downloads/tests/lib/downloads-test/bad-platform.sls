#!tuna
(import (downloads))

(define bad (downloads:artifact "a" "1" [windows-x86_64 (downloads:file "https://example.org/a" (make-string 64 #\0) 1 "a")]))

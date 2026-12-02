#!tuna
(import (keyboard) (options))

(define %delete (keyboard:key "DEL" (label "⌫") (aria-label "Delete") (width 3/2) (repeats)))

(define %control (keyboard:key (modifier control) (label "Ctrl") (aria-label "Control") (width 5/4)))

(define %space (keyboard:key "SPC" (label "") (aria-label "Space") (width 4) (repeats)))

(define %meta (keyboard:key (modifier meta) (label "Meta") (width 5/4)))

(define %return (keyboard:key "RET" (label "⏎") (aria-label "Return") (width 3/2)))

(keyboard:define-layout us
  (letters
    ("q" "w" "e" "r" "t" "y" "u" "i" "o" "p")
    ((keyboard:key gap (width 1/2)) "a" "s" "d" "f" "g" "h" "j" "k" "l" (keyboard:key gap (width 1/2)))
    ((keyboard:key (modifier shift) (label "⇧") (aria-label "Shift") (width 3/2))
     "z" "x" "c" "v" "b" "n" "m" %delete)
    ((keyboard:key (layer symbols) (label "?123") (aria-label "Symbols") (width 3/2))
     %control %space %meta %return))
  (symbols
    ("1" "2" "3" "4" "5" "6" "7" "8" "9" "0")
    ("-" "/" ":" ";" "(" ")" "$" "&" "@" "\"")
    ((keyboard:key (layer more) (label "#+=") (aria-label "More symbols") (width 3/2))
     "." "," "?" "!" "'" "`" "|" %delete)
    ((keyboard:key (layer letters) (label "ABC") (aria-label "Letters") (width 3/2))
     %control %space %meta %return))
  (more
    ("[" "]" "{" "}" "#" "%" "^" "*" "+" "=")
    ("_" "\\" "~" "<" ">" "$" "&" "@" "'" "\"")
    ((keyboard:key (layer symbols) (label "123") (aria-label "Symbols") (width 3/2))
     "." "," "?" "!" ";" ":" "|" %delete)
    ((keyboard:key (layer letters) (label "ABC") (aria-label "Letters") (width 3/2))
     %control %space %meta %return)))

(options:set! keyboard:layout us)

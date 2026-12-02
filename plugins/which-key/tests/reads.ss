(import (tuna) (test) (test-runner) (test-user) (web) (options) (tables) (timers) (commands) (keys) (which-key)
        (which-key-test))

(options:set! which-key:delay 0.5)

(tables:define-table first-keymap "Searched first.")

(tables:define-table second-keymap "Searched second.")

(tables:define-table versions-keymap "versions")

(define kept (list versions-keymap))

(define got '())

(define (take-got!) (let ([g (reverse got)]) (set! got '()) g))

(commands:define-command (read-in-keymaps)
  "Records the next key sequence, read in first-keymap and second-keymap."
  (set! got (cons (keys:read-key-sequence "Pick: " (list first-keymap second-keymap)) got)))

(commands:define-command (read-twice)
  "Records the next key sequence, read in first-keymap and second-keymap, then the one after it, read in versions-keymap."
  (let ([keys (keys:read-key-sequence "Pick: " (list first-keymap second-keymap))])
    (set! got (cons (keys:read-key-sequence (string-append "Pick after " keys ": ") (list versions-keymap)) got))))

(commands:define-command (read-kept) "Records the next key sequence, read in the list kept." (set! got (cons (keys:read-key-sequence "Kept: " kept) got)))

(commands:define-command (read-plain) "Records the next key sequence, read in no keymaps of its own." (set! got (cons (keys:read-key "Key: ") got)))

(keys:bind! first-keymap "h" which-key-test:honk)
(keys:bind! first-keymap "v" versions-keymap)
(keys:bind! first-keymap "z k" which-key-test:squeak)
(keys:bind! second-keymap "h" which-key-test:squeak)
(keys:bind! second-keymap "s" which-key-test:squeak)
(keys:bind! second-keymap "1" keys:digit-argument)
(keys:bind! second-keymap "-" keys:negative-argument)
(keys:bind! versions-keymap "n" which-key-test:honk)
(keys:bind! keys:global "C-c r" read-in-keymaps)
(keys:bind! keys:global "C-c t" read-twice)
(keys:bind! keys:global "C-c k" read-kept)
(keys:bind! keys:global "C-c p" read-plain)

(define (past-the-delay) (timers:sleep 0.7))

(define (shown) (test-runner:wait-until which-key-test:shows?))

(test "a sequence read in keymaps its reader gives starts a timer of which-key:delay seconds, then the popup lists their keys under the read's prompt"
  (test-user:press! "C-c r")
  (check-equal? #f (which-key-test:shows?))
  (shown)
  (check-equal? '("Pick: " ("h" "which-key-test:honk") ("s" "which-key-test:squeak") ("v" "+versions" label) ("z" "+prefix" label))
                (which-key-test:popup))
  (test-user:press! "s")
  (check-equal? '("s") (take-got!))
  (check-equal? #f (which-key-test:popup)))

(test "once shown, the popup of a read follows each key of its sequence at once, listing the keys under a prefix"
  (test-user:press! "C-c r")
  (shown)
  (test-user:press! "v")
  (check-equal? '("Pick: v" ("n" "which-key-test:honk")) (which-key-test:popup))
  (test-user:press! "n")
  (check-equal? '("v n") (take-got!))
  (test-user:press! "C-c r")
  (shown)
  (test-user:press! "z")
  (check-equal? '("Pick: z" ("k" "which-key-test:squeak")) (which-key-test:popup))
  (test-user:press! "k")
  (check-equal? '("z k") (take-got!))
  (check-equal? #f (which-key-test:popup)))

(test "a read that follows a key a shown read took shows at once; a later read waits for its own timer"
  (test-user:press! "C-c t")
  (shown)
  (test-user:press! "h")
  (test-runner:wait-until (lambda () (equal? (list versions-keymap) (keys:reading-keymaps (test-user:client)))))
  (check-equal? '("Pick after h: " ("n" "which-key-test:honk")) (which-key-test:popup))
  (test-user:press! "n")
  (check-equal? '("n") (take-got!))
  (check-equal? #f (which-key-test:popup))
  (test-user:press! "C-c r")
  (check-equal? #f (which-key-test:shows?))
  (shown)
  (test-user:press! "h")
  (check-equal? '("h") (take-got!)))

(test "a second read naming the same keymaps list waits for its own timer"
  (test-user:press! "C-c k")
  (shown)
  (test-user:press! "n")
  (check-equal? '("n") (take-got!))
  (test-user:press! "C-c k")
  (check-equal? #f (which-key-test:shows?))
  (shown)
  (test-user:press! "n")
  (check-equal? '("n") (take-got!)))

(test "a key read, which names no keymaps, shows no popup"
  (test-user:press! "C-c p")
  (past-the-delay)
  (check-equal? #f (which-key-test:shows?))
  (test-user:press! "x")
  (check-equal? '("x") (take-got!)))

(test "the popup of a read is drawn only for the client reading"
  (let ([one (test-user:client)] [two (test-user:open-client)])
    (test-user:press! one "C-c r")
    (shown)
    (check-equal? '("Pick: " #f) (list (car (which-key-test:popup one)) (which-key-test:popup two)))
    (test-user:press! one "h")
    (check-equal? '("h") (take-got!))
    (web:close-client! two)))

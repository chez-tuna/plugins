(import (tuna) (test) (test-runner) (options) (buffers) (views) (files) (modes) (auto-mode) (persist-text-scale) (persist-text-scale-test scales))

(define own-scale persist-text-scale-test/scales:own-scale)
(define adjust! persist-text-scale-test/scales:adjust!)
(define visit persist-text-scale-test/scales:visit)
(define named persist-text-scale-test/scales:named)
(define write-file! persist-text-scale-test/scales:write-file!)
(define home-file persist-text-scale-test/scales:home-file)

;; Each test here starts from what the ones before left kept, so the
;; fallback is on only where a test turns it on, as the owner's setting.
(options:set! persist-text-scale:fallback-to-previous? #f)

(define (entry category) (assoc category (persist-text-scale:scales)))

(test "a text-scale command keeps the buffer's scale under its category: a file's path, another buffer's name"
  (write-file! "a.txt" "one\n")
  (let ([a (visit "a.txt")] [notes (named "notes")])
    (adjust! a 2)
    (adjust! notes -1)
    (check-equal? (cons (list 'file (home-file "a.txt")) 2) (entry (list 'file (home-file "a.txt"))))
    (check-equal? (cons '(buffer "notes") -1) (entry '(buffer "notes")))
    (check-equal? '(buffer "notes") (car (car (persist-text-scale:scales))))
    (buffers:kill! notes)
    (buffers:kill! a)))

(test "a file visited again after its buffer was killed gets its scale back, and a reset is kept as #f"
  (write-file! "b.txt" "one\n")
  (let ([b (visit "b.txt")])
    (adjust! b 3)
    (buffers:kill! b))
  (let ([b (visit "b.txt")])
    (check-equal? 3 (own-scale b))
    (adjust! b 0)
    (check-equal? (cons (list 'file (home-file "b.txt")) #f) (entry (list 'file (home-file "b.txt"))))
    (buffers:kill! b))
  (check-equal? #f (own-scale (visit "b.txt"))))

(test "with the fallback on, a buffer reset with C-x C-0 keeps its reset, and a scale chosen later in another buffer does not reach it"
  (options:with ([persist-text-scale:fallback-to-previous? #t])
    (let ([a (named "reset-a")])
      (adjust! a 2)
      (adjust! a 0)
      (buffers:kill! a))
    (let ([b (named "reset-b")])
      (adjust! b 1)
      (check (own-scale b))
      (buffers:kill! b))
    (let ([a (named "reset-a")])
      (check-equal? #f (own-scale a))
      (check-equal? (cons '(buffer "reset-a") #f) (entry '(buffer "reset-a")))
      (buffers:kill! a))))

(test "with the fallback on, a kept scale restored moves to the front, so a buffer opened often outlasts new ones under the limit"
  (options:with ([persist-text-scale:fallback-to-previous? #t] [persist-text-scale:limit 3])
    (let* ([keep (named "often")] [kept (begin (adjust! keep 3) (own-scale keep))])
      (buffers:kill! keep)
      (let ([chooser (named "chooser")])
        (adjust! chooser 1)
        (check-equal? (+ kept 1) (own-scale chooser))
        (buffers:kill! chooser))
      (buffers:kill! (named "first-new"))
      (let ([again (named "often")])
        (check-equal? kept (own-scale again))
        (buffers:kill! again))
      (buffers:kill! (named "second-new"))
      (let ([again (named "often")])
        (check-equal? kept (own-scale again))
        (buffers:kill! again)))))

(test "with the fallback on, a file a picker's preview visits shows its kept scale"
  (options:with ([persist-text-scale:fallback-to-previous? #t])
    (write-file! "previewed.txt" "one\n")
    (let* ([b (visit "previewed.txt")] [kept (begin (adjust! b 2) (own-scale b))])
      (buffers:kill! b)
      (let ([preview (files:visit-temporarily (home-file "previewed.txt"))])
        (check-equal? kept (own-scale preview))
        (buffers:kill! preview)))))

(test "a buffer of a kept name gets its scale back when it gets its major mode, and a mode change keeps it"
  (let ([b (named "kept")])
    (adjust! b 2)
    (buffers:kill! b))
  (let ([b (named "kept")])
    (check-equal? 2 (own-scale b))
    (modes:set-major-mode modes:fundamental b)
    (check-equal? 2 (own-scale b))
    (buffers:kill! b)))

(test "internal buffers keep no scale"
  (let ([b (named " *internal*")])
    (adjust! b 1)
    (check-equal? #f (entry '(buffer " *internal*")))
    (buffers:kill! b)))

(test "with fallback-to-previous? a buffer with no entry takes the last scale chosen the first time it gets its mode, and keeps it as its own entry"
  (options:with ([persist-text-scale:fallback-to-previous? #t])
  (let* ([a (named "chosen")] [chosen (begin (adjust! a 2) (own-scale a))])
    (let ([b (named "new-one")])
      (check-equal? chosen (own-scale b))
      (check-equal? (cons '(buffer "new-one") chosen) (entry '(buffer "new-one")))
      (adjust! b 0)
      (modes:set-major-mode modes:fundamental b)
      (check-equal? #f (own-scale b))
      (buffers:kill! b))
    (adjust! a 0)
    (let ([c (named "after-reset")])
      (check-equal? #f (own-scale c))
      (buffers:kill! c))
    (buffers:kill! a))))

(test "without fallback-to-previous? a buffer with no entry keeps the default"
  (let ([a (named "chosen-2")])
    (adjust! a 1)
    (let ([b (named "new-two")])
      (check-equal? #f (own-scale b))
      (buffers:kill! b))
    (buffers:kill! a)))

(test "persist-text-scale:limit keeps the most recently changed entries"
  (options:with ([persist-text-scale:limit 2])
    (for-each (lambda (name) (let ([b (named name)]) (adjust! b 1) (buffers:kill! b))) '("x" "y" "z"))
    (check-equal? '((buffer "z") (buffer "y")) (map car (persist-text-scale:scales)))))

(test "persist-text-scale:category decides what shares a scale, a change reaches the category's other buffers, and #f keeps none"
  (options:with ([persist-text-scale:category (lambda (b) (and (member (buffers:name b) '("*Help*" "*Help*<2>")) '(help)))])
    (let ([help (named "*Help*")] [second (named "*Help*<2>")] [other (named "other")])
      (adjust! help 2)
      (adjust! other 1)
      (check-equal? (cons '(help) 2) (entry '(help)))
      (check-equal? 2 (own-scale second))
      (check-equal? #f (entry '(buffer "other")))
      (for-each buffers:kill! (list help second other)))))

(test "a file written under another path keeps its scale under the new path"
  (write-file! "old.txt" "one\n")
  (let ([b (visit "old.txt")])
    (adjust! b 2)
    (check-equal? 1 (length (test-runner:reports-during (lambda () (files:write-file (home-file "new.txt") b)))))
    (check-equal? (cons (list 'file (home-file "new.txt")) 2) (entry (list 'file (home-file "new.txt"))))
    (buffers:kill! b))
  (check-equal? 2 (own-scale (visit "new.txt"))))

(test "persist-text-scale:reset forgets every entry and keeps the last scale chosen, so with the fallback on a new buffer still takes it"
  (options:with ([persist-text-scale:fallback-to-previous? #t])
    (let* ([b (named "forgotten")] [last (begin (adjust! b 1) (own-scale b))])
      (persist-text-scale:reset #t)
      (check-equal? '() (persist-text-scale:scales))
      (check-equal? last (persist-text-scale:last-scale))
      (let ([c (named "after-forgetting")])
        (check-equal? last (own-scale c))
        (buffers:kill! c))
      (buffers:kill! b))))

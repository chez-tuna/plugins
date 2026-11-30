(import (tuna) (test) (test-user) (hooks) (buffers) (views) (layout) (layout-split) (jump-history) (search) (next-error) (occur) (isearch-test) (occur-test))

(define wins occur-test:wins)

(define b (occur-test:src! "one foo\ntwo\nfoo three foo\nfour\n"))

(occur-test:occur! (occur-test:rx "foo") 0 #f)

(test "a listing with matches is the list M-g n moves in"
  (check-equal? (occur-test:occur-buffer) (next-error:last-buffer)))

(test "M-g n in the source goes to the next match's line, selected, with *Occur*'s point on the match, and says so"
  (layout:select! (occur-test:source-view b))
  (occur-test:clear-messages!)
  (test-user:press! "M-g n")
  (check-equal? '(("src" 5 #t) ("*Occur*" 57 #f)) (wins))
  (check-equal? "Next locus from *Occur*" (occur-test:last-message))
  (test-user:press! "M-g n")
  (check-equal? '(("src" 13 #t) ("*Occur*" 63 #f)) (wins))
  (test-user:press! "M-g p")
  (check-equal? '(("src" 5 #t) ("*Occur*" 57 #f)) (wins)))

(test "M-g n is a jump, as a visit from any list is: it runs jump-history:after-jump with the line's matches"
  (let ([jumped '()])
    (define (note v) (set! jumped (cons (list (buffers:name (views:buffer v)) (jump-history:place-ranges)) jumped)))
    (hooks:add! jump-history:after-jump note)
    (layout:select! (occur-test:source-view b))
    (test-user:press! "C-u M-g n")
    (hooks:remove! jump-history:after-jump note)
    (check-equal? '(("src" ((5 8)))) jumped)))

(test "C-u M-g n goes to the first listed line; M-g n goes line by line, and past the last says No more matches"
  (test-user:press! "C-u M-g n")
  (check-equal? '(("src" 5 #t) ("*Occur*" 57 #f)) (wins))
  (check-equal? "First locus from *Occur*" (occur-test:last-message))
  (test-user:press! "M-g n")
  (check-equal? '(("src" 13 #t) ("*Occur*" 63 #f)) (wins))
  (check-equal? '("No more matches") (occur-test:reported "M-g n")))

(test "with *Occur* in no view, M-g n shows it again"
  (layout:select! (occur-test:occur-view))
  (test-user:press! "q")
  (layout:select! (occur-test:source-view b))
  (test-user:press! "C-u M-g n")
  (check (occur-test:occur-view))
  (check-equal? "one foo" (occur-test:where)))

(test "with *Occur* in two views, M-g n in the selected one moves in that view and leaves both listings"
  (layout:select! (occur-test:occur-view))
  (test-user:press! "C-x 2")
  (let ([second (layout:selected-view)])
    (test-user:press! "C-u M-g n")
    (check-equal? 2 (length (filter (lambda (v) (eq? (views:buffer v) (occur-test:occur-buffer))) (layout:views))))
    (check-equal? 57 (views:point second))))

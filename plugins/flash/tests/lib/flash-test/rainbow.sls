#!tuna
(import (test) (test-browser) (test-runner) (cdp page) (keys) (views) (layout) (buffers) (options) (flash))

;; A label is drawn as its element's ::before, so its colours are the
;; pseudo-element's.
(define (%label-colours page)
  (let* ([nodes (test-browser:call (lambda () (page-snapshot page '("background-color" "color"))))]
         [attribute (lambda (n name) (let ([a (assoc name (snapshot-node-attributes n))]) (and a (cdr a))))]
         [style (lambda (n name) (cdr (assoc name (snapshot-node-styles n))))])
    (let loop ([i 0] [acc '()])
      (if (= i (vector-length nodes))
          (reverse acc)
          (let* ([n (vector-ref nodes i)] [p (snapshot-node-parent n)])
            (loop (+ i 1)
                  (if (and p (string=? "::before" (snapshot-node-name n)) (attribute (vector-ref nodes p) "data-flash-label"))
                      (cons (list (attribute (vector-ref nodes p) "data-flash-rainbow") (style n "background-color") (style n "color"))
                            acc)
                      acc)))))))

;; Ten matches of a pattern no other view shows, each followed by a
;; space, so every label character is allowed.
(define (%colours-of page)
  (test-browser:press! page "C-c ; z q")
  (test-runner:wait-until (lambda () (= 10 (length (%label-colours page)))))
  (let ([colours (list-sort (lambda (a b) (< (string->number (car a)) (string->number (car b)))) (%label-colours page))])
    (test-runner:reports-during (lambda () (test-browser:press! page "C-g")))
    (test-browser:wait-for-applied page)
    colours))

(define (%distinct xs)
  (fold-left (lambda (acc x) (if (member x acc) acc (cons x acc))) '() xs))

;; The jump runs in the task of its key, so the option is set, not bound.
(define (check-rainbow! light dark)
  (options:set! flash:rainbow #t)
  (let* ([b (buffers:make (buffers:free-name "rainbow") (apply string-append (map (lambda (i) "zq ") (iota 10))))]
         [v (layout:selected-view)]
         [before (views:buffer v)])
    (views:set-buffer! v b)
    (views:set-point! v 0)
    (test-browser:wait-for-applied light)
    (test-browser:wait-for-applied dark)
    (let ([in-light (%colours-of light)] [in-dark (%colours-of dark)])
      (for-each
        (lambda (colours)
          (check-equal? (map (lambda (i) (number->string (+ i 1))) (iota 10)) (map car colours))
          (check-equal? 10 (length (%distinct (map cadr colours))))
          (check-equal? '() (filter (lambda (c) (or (equal? (cadr c) "rgba(0, 0, 0, 0)") (equal? (cadr c) (caddr c)))) colours)))
        (list in-light in-dark))
      (check (for-all (lambda (l d) (not (or (equal? (cadr l) (cadr d)) (equal? (caddr l) (caddr d))))) in-light in-dark)))
    (views:set-buffer! v before))
  (options:unset! flash:rainbow))

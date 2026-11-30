(import (tuna) (test) (test-user) (options) (keys) (buffers) (views) (layout) (layout-split) (files) (echo-area)
        (next-error) (diagnostics) (diagnostics-list) (diagnostics-list-test lists))

(options:set! diagnostics:check-delay #f)

(keys:bind! keys:global "C-c l b" diagnostics-list:show-buffer-diagnostics)

(mkdir diagnostics-list-test/lists:root)

(define notes (files:visit (diagnostics-list-test/lists:write-file! "notes.txt" "alpha beta gamma\ndelta epsilon\nzeta eta\n")))

(define word diagnostics-list-test/lists:word)

(layout:switch-to-buffer notes)

(define nv (layout:selected-view))

(define source (diagnostics:make-source))

(diagnostics:report! source notes
  (list (diagnostics-list-test/lists:mark notes "beta" (diagnostics:severity warning) "vague")
        (diagnostics-list-test/lists:mark notes "delta" (diagnostics:severity error) "wrong")
        (diagnostics-list-test/lists:mark notes "zeta" (diagnostics:severity info) "short")))

(diagnostics-list-test/lists:mode! notes #t)

(views:set-point! nv 1)

(test-user:press! "C-c l b")

(define lv (diagnostics-list-test/lists:list-view "notes.txt"))

(test "a shown list is the list M-g n moves in"
  (check-equal? (views:buffer lv) (next-error:last-buffer)))

(test "M-g n in the source goes to the next row's diagnostic in the selected view, selecting the row, and says so; M-g p goes back"
  (test-user:press! "M-g n")
  (check-equal? (list #t (word notes "delta") 1 "Next locus from *Diagnostics notes.txt*")
                (list (eq? (layout:selected-view) nv) (views:point nv) (diagnostics-list-test/lists:selected lv) (echo-area:current-message)))
  (test-user:press! "M-g p")
  (check-equal? (list #t (word notes "beta") 0) (list (eq? (layout:selected-view) nv) (views:point nv) (diagnostics-list-test/lists:selected lv))))

(test "a count past the last row stops at the last; C-u M-g n goes to the first"
  (test-user:press! "M-5 M-g n")
  (check-equal? (list (word notes "zeta") 2) (list (views:point nv) (diagnostics-list-test/lists:selected lv)))
  (test-user:press! "C-u M-g n")
  (check-equal? (list (word notes "beta") 0 "First locus from *Diagnostics notes.txt*")
                (list (views:point nv) (diagnostics-list-test/lists:selected lv) (echo-area:current-message))))

(test "from another buffer, the diagnostic's buffer comes to the selected view and the list keeps its own"
  (let ([other (buffers:make "other" "x\n")])
    (layout:switch-to-buffer other)
    (test-user:press! "M-g n")
    (check-equal? (list notes (word notes "delta") (views:buffer lv))
                  (list (views:buffer nv) (views:point nv) (views:buffer (diagnostics-list-test/lists:list-view "notes.txt"))))))

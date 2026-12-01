(import (tuna) (test) (test-runner) (test-user) (layout-split) (views) (editing) (echo-area) (minibuffer) (replace) (isearch-test) (replace-test) (minibuffer-test screen))

(define asked replace-test:asked)

(define text replace-test:text)

(define (at! p) (views:set-point! (isearch-test:view) p))

(define (prompt-for from to) (string-append "Query replacing " from " with " to ": (? for help) "))

(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(test "M-% reads the text and its replacement, then asks about each match: y and SPC replace, n and DEL skip, ! replaces the rest"
  (isearch-test:show! "r" "foo bar foo Foo FOO foo\n")
  (replace-test:replace! "M-%" "foo")
  (check-equal? #f (isearch-test:prompt))
  (test-user:type! "baz")
  (test-user:press! "RET")
  (check-equal? (list 4 (prompt-for "foo" "baz") "foo") (asked))
  (test-user:press! "y")
  (check-equal? (list 12 (prompt-for "foo" "baz") "foo") (asked))
  (test-user:press! "n")
  (check-equal? (list 16 (prompt-for "foo" "Baz") "Foo") (asked))
  (test-user:press! "SPC DEL")
  (check-equal? (list 24 (prompt-for "foo" "baz") "foo") (asked))
  (isearch-test:take-said!)
  (test-user:press! "!")
  (check-equal? '("baz bar foo Baz FOO baz\n" ("Replaced 3 occurrences") #f)
                (list (text) (isearch-test:take-said!) (replace-test:session))))

(test ". replaces and ends; q and RET end"
  (isearch-test:show! "r2" "a1 a2 a3 a4\n")
  (replace-test:replace! "M-%" "a" "b")
  (isearch-test:take-said!)
  (test-user:press! ".")
  (check-equal? '("b1 a2 a3 a4\n" #f ("Replaced 1 occurrence")) (list (text) (replace-test:session) (isearch-test:take-said!)))
  (at! 1)
  (replace-test:replace! "M-%" "")
  (check-equal? (list 5 (prompt-for "a" "b") "a") (asked))
  (test-user:press! "q")
  (check-equal? '("b1 a2 a3 a4\n" #f) (list (text) (replace-test:session)))
  (at! 1)
  (replace-test:replace! "M-%" "")
  (test-user:press! "RET")
  (check-equal? #f (replace-test:session))
  (isearch-test:take-said!))

(test ", replaces and stays on the replacement; the next answer goes on without replacing it again"
  (isearch-test:show! "r2" "a1 a2 a3 a4\n")
  (replace-test:replace! "M-%" "a" "b")
  (test-user:press! "n ,")
  (check-equal? (list "a1 b2 a3 a4\n" (list 5 (prompt-for "a" "b") "b")) (list (text) (asked)))
  (test-user:press! "y")
  (check-equal? (list "a1 b2 a3 a4\n" (list 8 (prompt-for "a" "b") "a")) (list (text) (asked)))
  (test-user:press! "q")
  (isearch-test:take-said!))

(test "^ goes back to the previous match without undoing it; a replaced one shows its replacement, which the next answer passes"
  (isearch-test:show! "r3" "x1 x2 x3 x4\n")
  (replace-test:replace! "M-%" "x" "y")
  (test-user:press! "n y")
  (check-equal? (list 8 (prompt-for "x" "y") "x") (asked))
  (test-user:press! "^")
  (check-equal? (list 5 (prompt-for "x" "y") "y") (asked))
  (test-user:press! "^")
  (check-equal? (list 2 (prompt-for "x" "y") "x") (asked))
  (test-user:press! "y")
  (check-equal? (list "y1 y2 x3 x4\n" (list 8 (prompt-for "x" "y") "x")) (list (text) (asked)))
  (test-user:press! "y")
  (check-equal? (list "y1 y2 y3 x4\n" (list 11 (prompt-for "x" "y") "x")) (list (text) (asked)))
  (test-user:press! "q")
  (isearch-test:take-said!))

(test "u takes back the last replacement and asks about it again; U takes back all of them"
  (isearch-test:show! "r4" "x1 x2 x3\n")
  (replace-test:replace! "M-%" "x" "y")
  (test-user:press! "y y")
  (check-equal? (list "y1 y2 x3\n" (list 8 (prompt-for "x" "y") "x")) (list (text) (asked)))
  (test-user:press! "u")
  (check-equal? (list "y1 x2 x3\n" (list 5 (prompt-for "x" "y") "x") 1)
                (list (text) (asked) (replace:session-count (replace-test:session))))
  (test-user:press! "y y")
  (check-equal? '("y1 y2 y3\n" #f) (list (text) (replace-test:session)))
  (isearch-test:show! "r5" "x1 x2 x3\n")
  (replace-test:replace! "M-%" "x" "y")
  (test-user:press! "y n U C-l")
  (check-equal? (list "x1 x2 x3\n" (list 2 (prompt-for "x" "y") "x") 0)
                (list (text) (asked) (replace:session-count (replace-test:session))))
  (test-user:press! "q")
  (isearch-test:take-said!))

(test "?, C-h and <f1> show every answer in the prompt until the next key"
  (isearch-test:show! "r6" "x1 x2\n")
  (replace-test:replace! "M-%" "x" "y")
  (for-each
    (lambda (key)
      (test-user:press! key)
      (let ([help (isearch-test:prompt)])
        (check-equal? '() (filter (lambda (answer) (not (contains? help answer)))
                                  '("y" "Y" "SPC" "n" "N" "DEL" "<delete>" "!" "." "," "^" "u" "U" "e" "E" "C-r" "C-w" "q" "RET"
                                    "?" "C-h" "<f1>" "C-l" "C-v" "<next>" "M-v" "<prior>" "C-M-v" "M-<next>" "C-M-V" "M-<prior>"
                                    "C-g"))))
      (test-user:press! "C-l")
      (check-equal? (prompt-for "x" "y") (isearch-test:prompt)))
    '("?" "C-h" "<f1>"))
  (test-user:press! "q")
  (isearch-test:take-said!))

(test "C-l recentres and the session stays"
  (isearch-test:show! "r6" "x1 x2\n")
  (replace-test:replace! "M-%" "x" "y")
  (test-user:press! "C-l")
  (check-equal? (list 2 (prompt-for "x" "y") "x") (asked))
  (test-user:press! "q")
  (isearch-test:take-said!))

(test "a key the keymap does not bind ends the session and then runs, the count said first"
  (isearch-test:show! "r6" "x1 x2\n")
  (replace-test:replace! "M-%" "x" "y")
  (isearch-test:take-said!)
  (test-user:press! "C-f")
  (check-equal? '(#f 3 "x1 x2\n" ("Replaced 0 occurrences")) (list (replace-test:session) (isearch-test:point) (text) (isearch-test:take-said!))))

(test "C-g ends the session and quits, keeping the replacements made"
  (isearch-test:show! "r6" "x1 x2\n")
  (replace-test:replace! "M-%" "x" "y")
  (test-user:press! "y")
  (check (isearch-test:cancelling! "C-g"))
  (check-equal? '(#f "y1 x2\n" "Quit") (list (replace-test:session) (text) (echo-area:current-message)))
  (isearch-test:take-said!))

(test "Y replaces as y does, and N and <delete> skip as n does"
  (isearch-test:show! "r7" "x1 x2 x3 x4\n")
  (replace-test:replace! "M-%" "x" "y")
  (test-user:press! "Y")
  (check-equal? (list "y1 x2 x3 x4\n" (list 5 (prompt-for "x" "y") "x")) (list (text) (asked)))
  (test-user:press! "N")
  (check-equal? (list 8 (prompt-for "x" "y") "x") (asked))
  (test-user:press! "<delete>")
  (check-equal? (list "y1 x2 x3 x4\n" (list 11 (prompt-for "x" "y") "x")) (list (text) (asked)))
  (test-user:press! "q")
  (isearch-test:take-said!))

(test "U says how many replacements it took back"
  (isearch-test:show! "u" "x1 x2 x3\n")
  (replace-test:replace! "M-%" "x" "y")
  (test-user:press! "y y U")
  (check-equal? '("x1 x2 x3\n" "Undid 2 replacements") (list (text) (isearch-test:prompt)))
  (test-user:press! "q")
  (isearch-test:take-said!))

(test "E asks for the replacement with exact case"
  (isearch-test:show! "ee" "x1\n")
  (replace-test:replace! "M-%" "x" "y")
  (test-user:press! "E")
  (check-equal? '("Edit replacement string (exact case): " "y") (list (minibuffer-test/screen:question) (minibuffer:input (minibuffer:current-prompt))))
  (check (isearch-test:cancelling! "C-g"))
  (isearch-test:take-said!))

(test "<next>, <prior>, C-M-v, M-<next>, C-M-V and M-<prior> scroll and the session stays"
  (isearch-test:show! "sc" "x1 x2\n")
  (layout-split:split-below #f)
  (replace-test:replace! "M-%" "x" "y")
  (for-each
    (lambda (key)
      (test-user:press! key)
      (check-equal? (list 2 (prompt-for "x" "y") "x") (asked)))
    '("<next>" "<prior>" "C-M-v" "M-<next>" "C-M-V" "M-<prior>"))
  (test-user:press! "q C-x 1")
  (isearch-test:take-said!))

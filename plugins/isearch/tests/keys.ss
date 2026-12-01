(import (tuna) (test) (test-user) (saved) (keys) (views) (editing) (minibuffer) (search) (isearch) (isearch-test) (minibuffer-test screen))

(define here isearch-test:here)

(define (reset!) (views:set-point! (isearch-test:view) 1))

(define b (isearch-test:show! "k" "foo bar foo baz\n"))

(test "C-g in a failing search goes back to the last state that matched; in a successful one it cancels, point back at the origin"
  (test-user:press! "C-s f o o x y")
  (check-equal? '(4 "Failing I-search: foo{xy}" "foo") (here))
  (test-user:press! "C-g")
  (check-equal? '(4 "I-search: foo" "foo") (here))
  (check (isearch-test:cancelling! "C-g"))
  (check-equal? '(1 #f #f) (here)))

(test "ESC cancels at once"
  (test-user:press! "C-s b a")
  (check-equal? '(7 "I-search: ba" "ba") (here))
  (check (isearch-test:cancelling! "ESC"))
  (check-equal? '(1 #f #f) (here)))

(test "a key isearch:keymap does not bind ends the search at the match and then runs"
  (test-user:press! "C-s b a z C-f")
  (check-equal? '(17 #f #f) (here))
  (reset!))

(test "a key the user binds in isearch:keymap keeps the search"
  (keys:bind! isearch:keymap "C-v" editing:forward-char)
  (test-user:press! "C-s f o C-v")
  (check-equal? '(4 "I-search: fo" "fo") (here))
  (test-user:press! "o")
  (check-equal? '(4 "I-search: foo" "foo") (here))
  (test-user:press! "RET")
  (keys:unbind! isearch:keymap "C-v")
  (reset!))

(test "a key that ends the search runs at the new match"
  (test-user:press! "C-s b a r C-f")
  (check-equal? '(9 #f #f) (here))
  (reset!))

(define finds 0)

(define (count-find find . args) (set! finds (+ finds 1)) (apply find args))

(test "adding to a failing literal search reads no text: the added part shows in isearch.fail and DEL takes it back"
  (advice-add! search:find count-find)
  (test-user:press! "C-s q")
  (check-equal? '(1 "Failing I-search: {q}" #f) (here))
  (set! finds 0)
  (test-user:press! "x y")
  (check-equal? (list 0 '(1 "Failing I-search: {qxy}" #f)) (list finds (here)))
  (test-user:press! "DEL DEL")
  (check-equal? '(1 "Failing I-search: {q}" #f) (here))
  (check (isearch-test:cancelling! "C-g C-g"))
  (test-user:press! "M-s w q x")
  (check-equal? (list 1 '(1 "Failing word I-search: {qx}" #f)) (list finds (here)))
  (check (isearch-test:cancelling! "C-g C-g"))
  (advice-remove! search:find count-find))

(test "a regexp searches again at each key, so one an unfinished pattern failed matches once it is closed"
  (advice-add! search:find count-find)
  (set! finds 0)
  (test-user:press! "C-M-s ( f o )")
  (check (positive? finds))
  (check-equal? '(3 "Regexp I-search: (fo)" "fo") (here))
  (test-user:press! "RET")
  (advice-remove! search:find count-find)
  (reset!))

(test "the search moves the primary cursor only"
  (views:add-cursor! (isearch-test:view) 12)
  (test-user:press! "C-s b a z RET")
  (check-equal? '(16 12) (map views:cursor-point (views:cursors (isearch-test:view))))
  (views:remove-cursor! (isearch-test:view) (cadr (views:cursors (isearch-test:view))))
  (reset!))

(test "a failing search whose case rule is exact says case-sensitive"
  (isearch-test:show! "cs" "Foo foo\n")
  (test-user:press! "C-s F o o f")
  (check-equal? '(4 "Failing case-sensitive I-search: Foo{f}" "Foo") (here))
  (check (isearch-test:cancelling! "C-g C-g"))
  (test-user:press! "C-s f o o f")
  (check-equal? '(4 "Failing I-search: foo{f}" "Foo") (here))
  (check (isearch-test:cancelling! "C-g C-g")))

(test "a paste is added as a yank: downcased while the search folds case, and quoted in a regexp search"
  (isearch-test:show! "pa" "axb foo a.b Foo\n")
  (test-user:press! "C-s")
  (keys:run-as-input (test-user:client) editing:paste "Foo")
  (test-user:settle)
  (check-equal? '(8 "I-search: foo" "foo") (here))
  (test-user:press! "RET")
  (reset!)
  (test-user:press! "C-M-s")
  (keys:run-as-input (test-user:client) editing:paste "a.b")
  (test-user:settle)
  (check-equal? '(12 "Regexp I-search: a\\.b" "a.b") (here))
  (test-user:press! "RET"))

(test "M-p opens M-e's prompt with the newest past search, and M-p and M-n there step through the history; RET searches"
  (saved:set! search:history '("bar" "foo"))
  (isearch-test:show! "mp" "foo bar foo baz\n")
  (test-user:press! "C-s M-p")
  (check-equal? '("bar" "I-search: ") (list (minibuffer:input (minibuffer:current-prompt)) (minibuffer-test/screen:question)))
  (test-user:press! "M-p")
  (check-equal? "foo" (minibuffer:input (minibuffer:current-prompt)))
  (test-user:press! "M-n")
  (check-equal? "bar" (minibuffer:input (minibuffer:current-prompt)))
  (test-user:press! "RET")
  (check-equal? '(8 "I-search: bar" "bar") (here))
  (test-user:press! "RET"))

(test "a click ends the search at the match, as a key the keymap does not bind does, and then runs"
  (isearch-test:show! "cl" "foo bar foo baz\n")
  (test-user:press! "C-s b a r")
  (test-user:click! (isearch-test:view) 13)
  (check-equal? '(13 #f #f) (here)))

(test "C-s with an active region keeps it active, following point to each match and after the search ends"
  (isearch-test:show! "rg" "foo bar baz\n")
  (views:set-mark! (isearch-test:view) 1)
  (views:set-point! (isearch-test:view) 3)
  (test-user:press! "C-s b a z")
  (check-equal? '(12 1) (list (isearch-test:point) (views:mark (isearch-test:view))))
  (test-user:press! "RET")
  (check-equal? '(12 1) (list (isearch-test:point) (views:mark (isearch-test:view)))))

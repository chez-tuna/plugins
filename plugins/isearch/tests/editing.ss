(import (tuna) (test) (test-runner) (test-user) (keys) (views) (minibuffer) (kill-ring) (search) (isearch) (isearch-test) (minibuffer-test screen))

(define here isearch-test:here)

(define (at! p) (views:set-point! (isearch-test:view) p))

(test "M-e reads the text in the minibuffer with the search's keymap off, and C-s or C-r there searches with what was read"
  (isearch-test:show! "e" "Foo bar foo baz Bar\n")
  (test-user:press! "C-s b a")
  (test-user:press! "M-e")
  (check-equal? "ba" (minibuffer:input (minibuffer:current-prompt)))
  (check-equal? #f (keys:prompt (test-user:client)))
  (test-user:press! "z C-s")
  (check-equal? '(16 "I-search: baz" "baz") (here))
  (test-user:press! "M-e")
  (test-user:press! "DEL DEL DEL f o o C-r")
  (check-equal? '(9 "I-search backward: foo" "foo") (here))
  (test-user:press! "RET"))

(test "RET in M-e's prompt searches from the current match's start"
  (isearch-test:show! "e" "foo x foo y foo x\n")
  (test-user:press! "C-s f o o C-s")
  (test-user:press! "M-e")
  (test-user:type! " x")
  (test-user:press! "RET")
  (check-equal? '(18 "I-search: foo x" "foo x") (here))
  (test-user:press! "RET"))

(test "a quit in M-e's prompt of a successful search cancels it, point back at the origin"
  (isearch-test:show! "e" "Foo bar foo baz Bar\n")
  (test-user:press! "C-s b a M-e")
  (check (isearch-test:cancelling! "C-g"))
  (check-equal? '(1 #f #f) (here)))

(test "a quit in M-e's prompt of a failing search quits the prompt once: the part that failed is rubbed out and the search goes on"
  (isearch-test:show! "e" "Foo bar foo baz Bar\n")
  (test-user:press! "C-s f o o z M-e")
  (check-equal? '() (test-runner:reports-during (lambda () (test-user:press! "C-g"))))
  (check-equal? '(4 "I-search: foo" "Foo") (here))
  (test-user:press! "RET"))

(test "with no text typed, RET reads the text and searches once"
  (isearch-test:show! "e" "Foo bar foo baz Bar\n")
  (test-user:press! "C-s RET")
  (test-user:type! "baz")
  (test-user:press! "RET")
  (check-equal? '(16 #f) (list (isearch-test:point) (keys:prompt (test-user:client)))))

(test "M-c switches between the fold and exact case rules and says which in the prompt; under smart it turns from the rule in effect"
  (isearch-test:show! "e" "Foo bar foo baz Bar\n")
  (test-user:press! "C-s f o o")
  (check-equal? '(4 "I-search: foo" "Foo") (here))
  (test-user:press! "M-c")
  (check-equal? '(12 "I-search: foo [case sensitive]" "foo") (here))
  (test-user:press! "M-c")
  (check-equal? '(12 "I-search: foo [case insensitive]" "foo") (here))
  (test-user:press! "RET")
  (at! 1)
  (test-user:press! "C-s B a r")
  (check-equal? '(20 "I-search: Bar" "Bar") (here))
  (test-user:press! "M-c")
  (check-equal? '(20 "I-search: Bar [case insensitive]" "Bar") (here))
  (test-user:press! "RET"))

(test "M-r switches to and from regexp, and M-s w to a word search, each searching again"
  (isearch-test:show! "e" "Foo bar foo baz Bar\n")
  (test-user:press! "C-s f . o")
  (check-equal? '(2 "Failing I-search: f{.o}" "F") (here))
  (test-user:press! "M-r")
  (check-equal? '(4 "Regexp I-search: f.o" "Foo") (here))
  (test-user:press! "M-r")
  (check-equal? '(4 "Failing I-search: {f.o}" "Foo") (here))
  (test-user:press! "C-M-d C-M-d C-M-d b a")
  (test-user:press! "M-s w")
  (check-equal? '(7 "Failing word I-search: {ba}" "ba") (here))
  (test-user:press! "RET"))

(test "M-c reads the case rule in effect from search, which counts no capital in an escape such as \\W"
  (isearch-test:show! "cw" "a foo b FOO\n")
  (test-user:press! "C-M-s \\ W f o o C-s")
  (check-equal? '(12 "Regexp I-search: \\Wfoo" " FOO") (here))
  (test-user:press! "M-c")
  (check-equal? '(12 "Failing case-sensitive regexp I-search: {\\Wfoo} [case sensitive]" " FOO") (here))
  (test-user:press! "C-s")
  (check-equal? '(6 "Overwrapped regexp I-search: \\Wfoo [case sensitive]" " foo") (here))
  (test-user:press! "RET"))

(test "M-s SPC switches lax whitespace and says which for a second"
  (isearch-test:show! "ws" "a  b a b\n")
  (test-user:press! "C-s a SPC b")
  (check-equal? '(5 "I-search: a b" "a  b") (here))
  (test-user:press! "M-s SPC")
  (check-equal? '(9 "I-search: a b [match spaces literally]" "a b") (here))
  (test-user:press! "M-s SPC")
  (check-equal? '(9 "I-search: a b [match spaces loosely]" "a b") (here))
  (test-user:press! "RET"))

(test "M-s i switches searching in folds and says which for a second"
  (isearch-test:show! "fi" "a b\n")
  (test-user:press! "C-s b M-s i")
  (check-equal? '(4 "I-search: b [match only visible text]" "b") (here))
  (test-user:press! "M-s i")
  (check-equal? '(4 "I-search: b [match also invisible text]" "b") (here))
  (test-user:press! "RET"))

(test "C-w adds the next word after the match, downcased under the smart rule; C-M-y adds a character"
  (isearch-test:show! "y" "Find This-Word now, Next.\n")
  (test-user:press! "C-s f i n d SPC C-w")
  (check-equal? '(10 "I-search: find this" "Find This") (here))
  (test-user:press! "C-M-y")
  (check-equal? '(11 "I-search: find this-" "Find This-") (here))
  (test-user:press! "RET"))

(test "M-s C-e adds the rest of the line"
  (isearch-test:show! "y" "Find This-Word now, Next.\n")
  (test-user:press! "C-s M-s C-e")
  (check-equal? '(26 "I-search: find this-word now, next." "Find This-Word now, Next.") (here))
  (test-user:press! "RET"))

(test "C-y adds the newest kill, and M-y replaces it with the next older"
  (isearch-test:show! "y" "Find This-Word now, Next.\n")
  (kill-ring:push! (list "Next"))
  (kill-ring:push! (list "now"))
  (test-user:press! "C-s C-y")
  (check-equal? '(19 "I-search: now" "now") (here))
  (test-user:press! "M-y")
  (check-equal? '(25 "I-search: next" "Next") (here))
  (test-user:press! "RET"))

(test "M-s M-< goes to the nth match from the start"
  (isearch-test:show! "m" "x a x b x c x\n")
  (at! 8)
  (test-user:press! "C-s x M-s M-<")
  (check-equal? '(2 "I-search: x" "x") (here))
  (test-user:press! "C-u 3 M-s M-<")
  (check-equal? '(10 "I-search: x" "x") (here))
  (test-user:press! "RET"))

(test "ending a search adds its text to search:history, a regexp's to search:regexp-history"
  (isearch-test:show! "h" "abc a.c\n")
  (test-user:press! "C-s a b c RET")
  (at! 1)
  (test-user:press! "C-M-s a . c RET")
  (check-equal? '("abc" "a.c") (list (car (search:history)) (car (search:regexp-history)))))

(test "M-s M-> and M-s M-< keep the search's direction"
  (isearch-test:show! "m" "x a x b x c x\n")
  (test-user:press! "C-s x M-s M->")
  (check-equal? '(14 "I-search: x" "x") (here))
  (test-user:press! "RET")
  (test-user:press! "C-r x M-s M-<")
  (check-equal? '(1 "I-search backward: x" "x") (here))
  (test-user:press! "RET"))

(test "C-w adds the next word when the next character or the one after it starts one, else a character"
  (isearch-test:show! "w" "foo-bar baz\n")
  (test-user:press! "C-s f o o C-w")
  (check-equal? '(8 "I-search: foo-bar" "foo-bar") (here))
  (test-user:press! "C-w")
  (check-equal? '(12 "I-search: foo-bar baz" "foo-bar baz") (here))
  (test-user:press! "RET"))

(test "C-M-z asks for a character and adds the text up to it, found ignoring case; a miss says so and the search goes on"
  (isearch-test:show! "z" "foo-bar baz Foo qux\n")
  (test-user:press! "C-s b C-M-z")
  (check-equal? "Yank until character: " (keys:prompt (test-user:client)))
  (test-user:press! "Z")
  (check-equal? '(11 "I-search: bar ba" "bar ba") (here))
  (test-user:press! "C-M-z #")
  (check-equal? '(11 "I-search: bar ba [`#' not found]" "bar ba") (here))
  (test-user:press! "RET"))

(test "M-s C-e at a line's end adds the newline and the next line"
  (isearch-test:show! "y" "foo qux\nfoo-bar again\nend\n")
  (test-user:press! "C-s q u x M-s C-e")
  (check-equal? '(22 "I-search: qux^Jfoo-bar again" "qux\nfoo-bar again") (here))
  (test-user:press! "RET"))

(test "a yank into a regexp search is quoted"
  (isearch-test:show! "q" "axb a.b\n")
  (kill-ring:push! (list "a.b"))
  (test-user:press! "C-M-s C-y")
  (check-equal? '(8 "Regexp I-search: a\\.b" "a.b") (here))
  (test-user:press! "RET"))

(test "a yank is downcased only while the search folds case"
  (isearch-test:show! "c" "foobar FooBar\n")
  (test-user:press! "C-s F C-w")
  (check-equal? '(14 "I-search: FooBar" "FooBar") (here))
  (test-user:press! "RET")
  (at! 1)
  (kill-ring:push! (list "Bar"))
  (test-user:press! "C-s M-c M-c C-y")
  (check-equal? "bar" (search:query-text (isearch:search-query (isearch:current (test-user:client)))))
  (test-user:press! "RET"))

(test "a yank in a backward search keeps the match's start, though the match then ends past the origin"
  (isearch-test:show! "b" "foo-bar baz\n")
  (at! 4)
  (test-user:press! "C-r f o o C-M-y")
  (check-equal? '(1 "I-search backward: foo-" "foo-") (here))
  (test-user:press! "RET"))

(test "while the search fails, each yank goes on from where the last one ended"
  (isearch-test:show! "f" "foo bar baz\n")
  (test-user:press! "C-s f o o x C-w")
  (check-equal? '(4 "Failing I-search: foo{x bar}" "foo") (here))
  (test-user:press! "C-w")
  (check-equal? '(4 "Failing I-search: foo{x bar baz}" "foo") (here))
  (check (isearch-test:cancelling! "C-g C-g")))

(test "M-e puts the cursor at the start of the part that fails, or at the end"
  (isearch-test:show! "e" "foo bar\n")
  (let ([cursor (lambda () (let ([p (minibuffer:current-prompt)]) (- (views:point (minibuffer:prompt-view p)) (minibuffer:input-start p))))])
    (test-user:press! "C-s f o o x y M-e")
    (check-equal? '("fooxy" 3) (list (minibuffer:input (minibuffer:current-prompt)) (cursor)))
    (check-equal? '() (test-runner:reports-during (lambda () (test-user:press! "C-g"))))
    (check-equal? #f (minibuffer:current-prompt))
    (check (isearch-test:cancelling! "C-g"))
    (test-user:press! "C-s b a M-e")
    (check-equal? '("ba" 2) (list (minibuffer:input (minibuffer:current-prompt)) (cursor)))
    (check (isearch-test:cancelling! "C-g"))))

(test "while M-e's prompt reads, the matches of its input are highlighted, and the highlight goes with the prompt"
  (isearch-test:show! "hl" "foo bar baz bar\n")
  (let ([v (isearch-test:view)])
    (test-user:press! "C-s M-e")
    (test-user:type! "ba")
    (test-runner:wait-until (lambda () (= 3 (length (isearch-test:faced (test-user:client) v)))))
    (check-equal? '(("match.other" "ba") ("match.other" "ba") ("match.other" "ba")) (isearch-test:faced (test-user:client) v))
    (check (isearch-test:cancelling! "C-g"))
    (check-equal? '() (isearch-test:faced (test-user:client) v))))

(test "RET with no text asks Search: or Search backward:, and an empty answer there or to M-e takes the newest past search"
  (isearch-test:show! "n" "Foo bar foo baz Bar\n")
  (test-user:press! "C-s RET")
  (check-equal? "Search: " (minibuffer-test/screen:question))
  (check (isearch-test:cancelling! "C-g"))
  (test-user:press! "C-r RET")
  (check-equal? "Search backward: " (minibuffer-test/screen:question))
  (check (isearch-test:cancelling! "C-g"))
  (test-user:press! "C-s b a z RET")
  (at! 1)
  (test-user:press! "C-s M-e RET")
  (check-equal? '(16 "I-search: baz" "baz") (here))
  (test-user:press! "RET")
  (at! 1)
  (test-user:press! "C-s RET RET")
  (check-equal? '(16 #f #f) (here)))

(test "RET adds the whole typed text to the history, a failing search's too"
  (isearch-test:show! "h2" "foo bar\n")
  (test-user:press! "C-s f o o x y RET")
  (check-equal? '(4 "fooxy") (list (isearch-test:point) (car (search:history)))))

(test "M-y not after a yank adds the newest kill"
  (isearch-test:show! "my" "foo now bar\n")
  (kill-ring:push! (list "now"))
  (test-user:press! "C-s M-y")
  (check-equal? '(8 "I-search: now" "now") (here))
  (test-user:press! "RET"))

(define scans 0)

(define (count-scan scan . args) (set! scans (+ scans 1)) (apply scan args))

(test "with isearch:lazy-highlight none, M-e's prompt highlights nothing"
  (isearch-test:show! "hn" "foo bar baz bar\n")
  (isearch-test:with-setting isearch:lazy-highlight 'none
    (lambda ()
      (test-user:press! "C-s M-e")
      (advice-add! search:scan count-scan)
      (set! scans 0)
      (test-user:type! "bar")
      (advice-remove! search:scan count-scan)
      (check-equal? 0 scans)
      (check (isearch-test:cancelling! "C-g")))))

(test "under isearch:lazy-highlight-no-delay-length, M-e's prompt highlights only after isearch:lazy-highlight-delay"
  (isearch-test:show! "hd" "foo bar baz bar\n")
  (isearch-test:with-setting isearch:lazy-highlight-delay 30
    (lambda ()
      (test-user:press! "C-s M-e")
      (advice-add! search:scan count-scan)
      (set! scans 0)
      (test-user:type! "ba")
      (advice-remove! search:scan count-scan)
      (check-equal? 0 scans)
      (check (isearch-test:cancelling! "C-g")))))

(test "with isearch:lazy-highlight-cleanup off, M-e's highlight stays after its prompt, until isearch:clear-highlights"
  (isearch-test:show! "hc" "foo bar baz bar\n")
  (let ([v (isearch-test:view)])
    (isearch-test:with-setting isearch:lazy-highlight-cleanup #f
      (lambda ()
        (test-user:press! "C-s M-e")
        (test-user:type! "bar")
        (test-runner:wait-until (lambda () (= 2 (length (isearch-test:faced (test-user:client) v)))))
        (check (isearch-test:cancelling! "C-g"))
        (check-equal? '(("match.other" "bar") ("match.other" "bar")) (isearch-test:faced (test-user:client) v))
        (isearch:clear-highlights v)
        (check-equal? '() (isearch-test:faced (test-user:client) v))))))

(test "with isearch:lazy-count on, M-e's prompt shows the total before its question once it is counted"
  (isearch-test:show! "ht" "foo bar baz bar\n")
  (isearch-test:with-setting isearch:lazy-count #t
    (lambda ()
      (test-user:press! "C-s M-e")
      (test-user:type! "bar")
      (test-runner:wait-until (lambda () (equal? "2 I-search: " (minibuffer-test/screen:question))))
      (test-user:press! "DEL DEL DEL")
      (check-equal? "I-search: " (minibuffer-test/screen:question))
      (check (isearch-test:cancelling! "C-g")))))

(import (tuna) (test) (test-user) (test-runner) (hooks) (options) (modes) (buffers) (views) (layout) (echo-area) (minibuffer)
        (completion) (completion-list) (completion-popup) (editing) (completion-test sessions) (minibuffer-test reading)
        (indentation-test nesting))

(define (raised? who message)
  (lambda (c)
    (and (who-condition? c) (eq? who (condition-who c))
         (message-condition? c) (string=? message (condition-message c)))))

(define (word-start)
  (let* ([v (views:current)] [buffer (views:buffer v)] [p (views:point v)]
         [s (editing:forward-word-position buffer p -1)])
    (and (< s p) (= (editing:forward-word-position buffer s 1) p) s)))

(define exits '())

(define (exit-noting name)
  (lambda (value status) (set! exits (cons (list name value status (test-user:text)) exits))))

(define greek
  (completion:source (candidates (vector "alpha" "alphabet" "alpine" "beta" "unique")) (exit (exit-noting 'greek))))

(define (greek-region)
  (let ([s (word-start)])
    (and s (completion:region s (views:point (views:current)) (list greek)))))

(define (session) (completion-test/sessions:session))

(define (texts) (completion-test/sessions:texts (session)))

(define (start-at-point minimum) (minibuffer-test/reading:result (minibuffer-test/reading:start! (lambda () (completion:start-at-point minimum)))))

(define (with-region entry thunk)
  (hooks:add! completion:find-region entry)
  (thunk)
  (when (session) (test-user:press! "C-g"))
  (hooks:remove! completion:find-region entry))

(test "start-at-point starts a session only when the region holds the minimum before point; nothing is selected"
  (with-region greek-region
    (lambda ()
      (test-user:show! "alp|")
      (check-equal? #f (start-at-point 4))
      (check-equal? #f (session))
      (check-equal? #t (start-at-point 3))
      (check-equal? '("alpha" "alpine" "alphabet") (texts))
      (check-equal? #f (completion:selected (session)))
      (check-equal? #f (completion:session-prompt (session))))))

(test "a trigger character right before point starts a session whatever the minimum"
  (with-region
    (lambda ()
      (let ([p (views:point (views:current))])
        (completion:region p p (list greek) (list #\.))))
    (lambda ()
      (test-user:show! "x.|")
      (check-equal? #t (start-at-point 5))
      (check-equal? '("beta" "alpha" "alpine" "unique" "alphabet") (texts)))))

(define (show-indented! marked)
  (test-user:show! marked)
  (modes:set-major-mode indentation-test/nesting:mode (views:buffer (layout:selected-view))))

(test "with editing:tab-always-indent complete, TAB on a line already indented opens a session at point"
  (options:set! editing:tab-always-indent 'complete)
  (with-region greek-region
    (lambda ()
      (show-indented! "alp|")
      (test-user:press! "TAB")
      (check-equal? '("alpha" "alpine" "alphabet") (texts))
      (check-equal? "alp|" (test-user:text))))
  (options:unset! editing:tab-always-indent))

(test "where no source gives a region, TAB says nothing and the next entry of editing:tab-functions runs"
  (let* ([calls 0] [later (lambda () (set! calls (+ calls 1)) #t)])
    (options:set! editing:tab-always-indent 'complete)
    (hooks:add! editing:tab-functions later 10)
    (with-region greek-region
      (lambda ()
        (show-indented! "alp |")
        (test-user:press! "TAB")
        (check-equal? #f (session))
        (check-equal? 1 calls)
        (check-equal? #f (echo-area:current-message))))
    (hooks:remove! editing:tab-functions later)
    (options:unset! editing:tab-always-indent)))

(test "C-M-i after a word that is a match and the start of a longer one opens the session on both"
  (with-region greek-region
    (lambda ()
      (test-user:show! "alpha|")
      (test-user:press! "C-M-i")
      (check-equal? '("alpha" "alphabet") (texts)))))

(test "C-M-i on a word with one match puts it in, ends the session and calls its exit with finished"
  (set! exits '())
  (with-region greek-region
    (lambda ()
      (test-user:show! "x uni|")
      (test-user:press! "C-M-i")
      (check-equal? "x unique|" (test-user:text))
      (check-equal? #f (session))
      (check-equal? '((greek "unique" finished "x unique|")) exits))))

(test "C-M-i on a word that already is the one match says Sole match, ends the session and calls its exit with finished"
  (set! exits '())
  (with-region greek-region
    (lambda ()
      (test-user:show! "unique|")
      (test-user:press! "C-M-i")
      (check-equal? '("unique|" #f "Sole match") (list (test-user:text) (session) (echo-area:current-message)))
      (check-equal? '((greek "unique" finished "unique|")) exits))))

(define (whole-word-region)
  (let* ([v (views:current)] [buffer (views:buffer v)] [p (views:point v)]
         [s (editing:forward-word-position buffer p -1)] [e (editing:forward-word-position buffer s 1)])
    (and (< s p) (completion:region s e (list greek)))))

(test "C-M-i with point inside a word that already is the one match moves point to the word's end, as it says Sole match"
  (set! exits '())
  (with-region whole-word-region
    (lambda ()
      (test-user:show! "uni|que")
      (test-user:press! "C-M-i")
      (check-equal? '("unique|" #f "Sole match") (list (test-user:text) (session) (echo-area:current-message)))
      (check-equal? '((greek "unique" finished "unique|")) exits))))

(test "C-M-i puts in the longest common start of the matches, and the session goes on over them with none selected"
  (with-region greek-region
    (lambda ()
      (test-user:show! "alph|")
      (test-user:press! "C-M-i")
      (check-equal? "alpha|" (test-user:text))
      (check-equal? '("alpha" "alphabet") (texts))
      (check-equal? #f (completion:selected (session))))))

(test "start-at-point, as completion-popup starts by itself, puts in no common start and completes no sole match"
  (set! exits '())
  (with-region greek-region
    (lambda ()
      (test-user:show! "alph|")
      (check-equal? #t (start-at-point 0))
      (check-equal? '("alph|" ("alpha" "alphabet")) (list (test-user:text) (texts)))
      (test-user:press! "C-g")
      (test-user:show! "uni|")
      (check-equal? #t (start-at-point 0))
      (check-equal? '("uni|" ("unique")) (list (test-user:text) (texts)))
      (check-equal? '() exits))))

(test "complete-from-entry completes as C-M-i does: one match is put in and its exit called with finished"
  (set! exits '())
  (test-user:show! "uni|")
  (check-equal? #t (minibuffer-test/reading:result (minibuffer-test/reading:start! (lambda () (completion:complete-from-entry greek-region)))))
  (check-equal? '("unique|" #f) (list (test-user:text) (session)))
  (check-equal? '((greek "unique" finished "unique|")) exits))

(test "when the sources first answer after the key, their one match is put in then"
  (set! exits '())
  (let* ([emit #f]
         [later (lambda ()
                  (let ([s (word-start)])
                    (and s (completion:region s (views:point (views:current))
                             (list (completion:source (stream (lambda (e) (set! emit e) (lambda (prefix) (void))))
                                     (exit (exit-noting 'later))))))))])
    (with-region later
      (lambda ()
        (test-user:show! "ze|")
        (test-user:press! "C-M-i")
        (check-equal? "ze|" (test-user:text))
        (emit (vector "zebra"))
        (emit 'done)
        (test-runner:wait-until (lambda () (not (session))))
        (check-equal? "zebra|" (test-user:text))
        (check-equal? '((later "zebra" finished "zebra|")) exits)))))

(define (fruit-fallback)
  (let ([s (word-start)])
    (and s (completion:fallback-region s (views:point (views:current))
             (list (completion:source (candidates (vector "apple" "avocado"))))))))

(define (aqua-region)
  (let ([s (word-start)])
    (and s (completion:region s (views:point (views:current))
             (list (completion:source (candidates (vector "aqua")) (exit (exit-noting 'aqua))))))))

(test "after C-M-i has answered, typing that makes a fallback region give way to a region of one match completes nothing"
  (set! exits '())
  (hooks:add! completion:find-region fruit-fallback -2)
  (hooks:add! completion:find-region aqua-region -1)
  (test-user:show! "a|")
  (test-user:press! "C-M-i")
  (check-equal? '("apple" "avocado") (texts))
  (test-user:type! "q")
  (check-equal? '("aq|" ()) (list (test-user:text) exits))
  (check-equal? '("aqua") (texts))
  (test-user:press! "C-g")
  (hooks:remove! completion:find-region fruit-fallback)
  (hooks:remove! completion:find-region aqua-region))

(test "in the popup the first move selects the first row, since nothing was selected"
  (with-region greek-region
    (lambda ()
      (test-user:show! "alp|")
      (test-user:press! "C-M-i")
      (let ([selected (lambda () (completion-test/sessions:selected-text (session)))])
        (test-user:press! "M-n")
        (check-equal? "alpha" (selected))
        (test-user:press! "M-n")
        (check-equal? "alpine" (selected))
        (test-user:press! "M-p")
        (check-equal? "alpha" (selected))
        (test-user:press! "<down>")
        (check-equal? "alpine" (selected))
        (test-user:press! "M->")
        (check-equal? "alphabet" (selected))
        (test-user:press! "M-<")
        (check-equal? "alpha" (selected))))))

(test "RET with a match selected puts it in place of the word, ends the session and calls its source's exit with finished"
  (set! exits '())
  (with-region greek-region
    (lambda ()
      (test-user:show! "x alp|")
      (test-user:press! "C-M-i M-n M-n RET")
      (check-equal? "x alpine|" (test-user:text))
      (check-equal? #f (session))
      (check-equal? '((greek "alpine" finished "x alpine|")) exits))))

(test "RET with nothing selected types a newline and ends the session, calling no exit"
  (set! exits '())
  (with-region greek-region
    (lambda ()
      (test-user:show! "alp|")
      (test-user:press! "C-M-i RET")
      (check-equal? "alp\n|" (test-user:text))
      (check-equal? #f (session))
      (check-equal? '() exits))))

(test "typing goes on in the session, SPC ends it, and so does moving point out of the region"
  (with-region greek-region
    (lambda ()
      (test-user:show! "alp|")
      (test-user:press! "C-M-i")
      (test-user:type! "i")
      (check-equal? '("alpine") (texts))
      (test-user:press! "C-a")
      (check-equal? #f (session))
      (test-user:show! "alp|")
      (test-user:press! "C-M-i")
      (check (session))
      (test-user:type! " ")
      (check-equal? #f (session)))))

(test "C-g ends the session and leaves the text, calling no exit"
  (set! exits '())
  (with-region greek-region
    (lambda ()
      (test-user:show! "alp|")
      (test-user:press! "C-M-i M-n C-g")
      (check-equal? #f (session))
      (check-equal? "alp|" (test-user:text))
      (check-equal? '() exits))))

(test "typing what matches nothing hides the session's matches, and DEL brings them back"
  (with-region greek-region
    (lambda ()
      (test-user:show! "alp|")
      (test-user:press! "C-M-i")
      (test-user:type! "z")
      (check (session))
      (check-equal? '() (texts))
      (test-user:press! "DEL")
      (check-equal? '("alpha" "alpine" "alphabet") (texts)))))

(test "TAB with nothing selected puts in the longest common start of the matches, and the session goes on"
  (with-region greek-region
    (lambda ()
      (test-user:show! "alp|")
      (test-user:press! "C-M-i")
      (test-user:type! "h")
      (check-equal? '("alpha" "alphabet") (texts))
      (test-user:press! "TAB")
      (check-equal? "alpha|" (test-user:text))
      (check-equal? '("alpha" "alphabet") (texts)))))

(test "TAB's common start is of the inputs the matches make, each its source's prefix and its text, though the sources split differently"
  (let* ([after-slash (lambda (input)
                        (let loop ([i (string-length input)])
                          (cond [(= i 0) 0] [(char=? (string-ref input (- i 1)) #\/) i] [else (loop (- i 1))])))]
         [two-region (lambda ()
                       (completion:region 1 (views:point (views:current))
                         (list (completion:source (candidates (vector "main.sls" "mainly")) (split after-slash))
                               (completion:source (candidates (vector "lib/maint"))))))])
    (with-region two-region
      (lambda ()
        (test-user:show! "lib/ma|")
        (check-equal? #t (start-at-point 0))
        (check-equal? '("mainly" "main.sls" "lib/maint") (texts))
        (check-equal? #f (completion:selected (session)))
        (test-user:press! "TAB")
        (check-equal? "lib/main|" (test-user:text))
        (check-equal? '("mainly" "main.sls" "lib/maint") (texts))))))

(define tabbed
  (completion:source (candidates (vector "apple" "applet" "apricot")) (split (lambda (input) (min 2 (string-length input))))
    (exit (exit-noting 'tabbed))))

(define (tabbed-region)
  (let* ([v (views:current)] [point (views:point v)] [text (minibuffer-test/reading:buffer-text (views:buffer v))]
         [start (let loop ([i point]) (if (or (= i 1) (char=? (string-ref text (- i 2)) #\space)) i (loop (- i 1))))])
    (and (< start point) (completion:region start point (list tabbed)))))

(test "TAB on a selected match that keeps a lead before it puts the match in and goes on, calling no exit; RET then calls the chosen one's"
  (set! exits '())
  (with-region tabbed-region
    (lambda ()
      (test-user:show! "x/appl|")
      (check-equal? #t (start-at-point 0))
      (test-user:press! "M-n TAB")
      (check-equal? "x/apple|" (test-user:text))
      (check-equal? '() exits)
      (check-equal? '("apple" "applet") (texts))
      (test-user:press! "M-n M-n RET")
      (check-equal? #f (session))
      (check-equal? '((tabbed "applet" finished "x/applet|")) exits))))

(test "typing on after TAB changes the match's text, so no exit is called"
  (set! exits '())
  (with-region tabbed-region
    (lambda ()
      (test-user:show! "x/appl|")
      (check-equal? #t (start-at-point 0))
      (test-user:press! "M-n TAB")
      (test-user:type! "x")
      (test-user:press! "C-g")
      (check-equal? #f (session))
      (check-equal? '() exits))))

(test "TAB on the one match left ends the session with finished"
  (set! exits '())
  (with-region tabbed-region
    (lambda ()
      (test-user:show! "x/appl|")
      (test-user:press! "C-M-i M-n M-n TAB")
      (check-equal? #f (session))
      (check-equal? '((tabbed "applet" finished "x/applet|")) exits))))

(test "a region of two sources calls the exit of the source whose candidate was chosen"
  (set! exits '())
  (let ([two (lambda ()
               (let ([s (word-start)])
                 (and s (completion:region s (views:point (views:current))
                          (list (completion:source (candidates (vector "apple")) (exit (exit-noting 'fruit)))
                                (completion:source (candidates (vector "avocado")) (exit (exit-noting 'vegetable))))))))])
    (with-region two
      (lambda ()
        (test-user:show! "a|")
        (test-user:press! "C-M-i")
        (check-equal? '("apple" "avocado") (texts))
        (test-user:press! "M-n M-n RET")
        (check-equal? '((vegetable "avocado" finished "avocado|")) exits)))))

(test "a read calls no exit"
  (set! exits '())
  (let ([r (minibuffer-test/reading:start! (lambda () (completion:read "Fruit: " (list (completion:source (candidates (vector "apple")) (exit (exit-noting 'read)))) #f)))])
    (test-user:press! "RET")
    (check-equal? "apple" (minibuffer-test/reading:result r))
    (check-equal? '() exits)))

(define (zeds)
  (let ([s (word-start)])
    (and s (completion:region s (views:point (views:current)) (list (completion:source (candidates (vector "zeta" "zero")) (styles (list completion:substring))))))))

(define (greek-fallback)
  (let ([s (word-start)])
    (and s (completion:fallback-region s (views:point (views:current)) (list (completion:source (candidates (vector "alpha" "almond"))))))))

(test "C-M-i in a region whose sources find nothing says No match once, and the session stays"
  (with-region zeds
    (lambda ()
      (test-user:show! "q|")
      (test-user:press! "C-M-i")
      (check (session))
      (check-equal? '() (texts))
      (check-equal? "No match" (echo-area:current-message))
      (test-user:type! "q")
      (check-equal? #f (echo-area:current-message)))))

(test "a fallback region whose sources find nothing gives way to the next entry's region, at the start and as the text changes"
  (hooks:add! completion:find-region greek-fallback -2)
  (hooks:add! completion:find-region zeds -1)
  (test-user:show! "al|")
  (test-user:press! "C-M-i")
  (check-equal? '("alpha" "almond") (texts))
  (test-user:press! "C-g")
  (test-user:show! "ze|")
  (test-user:press! "C-M-i")
  (check-equal? '("zero" "zeta") (texts))
  (test-user:press! "C-g")
  (test-user:show! "al|")
  (test-user:press! "C-M-i")
  (test-user:type! "x")
  (check-equal? '() (texts))
  (test-user:press! "DEL DEL")
  (check-equal? '("zeta") (texts))
  (test-user:press! "C-g")
  (hooks:remove! completion:find-region greek-fallback)
  (hooks:remove! completion:find-region zeds))

(test "a fallback stream gives way once it has said done; with no region after it C-M-i says No match then, and start-at-point says nothing"
  (let* ([emit #f]
         [empty-stream (lambda ()
                         (let ([s (word-start)])
                           (and s (completion:fallback-region s (views:point (views:current))
                                    (list (completion:source (stream (lambda (e) (set! emit e) (lambda (prefix) (void))))))))))])
    (hooks:add! completion:find-region empty-stream)
    (test-user:show! "xy|")
    (test-user:press! "C-M-i")
    (check (session))
    (check-equal? #f (echo-area:current-message))
    (emit 'done)
    (test-runner:wait-until (lambda () (not (session))))
    (check-equal? "No match" (echo-area:current-message))
    (test-user:show! "xy|")
    (echo-area:message! "")
    (check-equal? #t (start-at-point 0))
    (emit 'done)
    (test-runner:wait-until (lambda () (not (session))))
    (check-equal? #f (echo-area:current-message))
    (hooks:remove! completion:find-region empty-stream)))

(test "complete-from-entry uses one entry, ignoring the hook, and calls its procedure when a fallback region finds nothing"
  (hooks:add! completion:find-region zeds)
  (test-user:show! "al|")
  (check-equal? #t (minibuffer-test/reading:result (minibuffer-test/reading:start! (lambda () (completion:complete-from-entry zeds)))))
  (check-equal? '() (texts))
  (test-user:press! "C-g")
  (check-equal? #t (minibuffer-test/reading:result (minibuffer-test/reading:start! (lambda () (completion:complete-from-entry greek-fallback)))))
  (check-equal? '("alpha" "almond") (texts))
  (test-user:press! "C-g")
  (test-user:show! "q|")
  (let ([said 0])
    (check-equal? #t (minibuffer-test/reading:result (minibuffer-test/reading:start! (lambda () (completion:complete-from-entry greek-fallback (lambda () (set! said (+ said 1))))))))
    (check-equal? (list #f 1) (list (session) said)))
  (test-user:show! "q |")
  (check-equal? #f (minibuffer-test/reading:result (minibuffer-test/reading:start! (lambda () (completion:complete-from-entry greek-fallback)))))
  (hooks:remove! completion:find-region zeds))

(test "the procedures that start sessions at point check their arguments"
  (check-raises (raised? 'completion:complete-from-entry "not a procedure") (completion:complete-from-entry 'greek))
  (check-raises (raised? 'completion:start-at-point "not a procedure") (completion:start-at-point 0 "No match"))
  (check-raises (raised? 'completion:fallback-region "not a start and an end") (completion:fallback-region 3 1 '())))

(test "a session at point waits for its sources' first answer: busy with no matches at the key, and No match only once they answer"
  (let* ([emit #f]
         [later (lambda ()
                  (let ([s (word-start)])
                    (and s (completion:region s (views:point (views:current))
                             (list (completion:source (stream (lambda (e) (set! emit e) (lambda (prefix) (void))))))))))])
    (with-region later
      (lambda ()
        (test-user:show! "zz|")
        (test-user:press! "C-M-i")
        (check-equal? #t (completion:session-busy? (session)))
        (check-equal? '() (texts))
        (check-equal? #f (echo-area:current-message))
        (emit 'done)
        (test-runner:wait-until (lambda () (equal? "No match" (echo-area:current-message))))
        (check (session))))))

(test "a session at point in a prompt is no read's: the prompt keeps its input, and the choice goes into it"
  (let ([prompt-words (lambda ()
                        (let ([p (minibuffer:current-prompt)])
                          (and p (eq? (views:current) (minibuffer:prompt-view p))
                               (completion:region (minibuffer:input-start p) (views:point (views:current))
                                 (list (completion:source (candidates (vector "alpha" "almond"))))))))])
    (with-region prompt-words
      (lambda ()
        (let ([r (minibuffer-test/reading:start! (lambda () (minibuffer:read "Eval: " #f)))])
          (test-user:type! "al")
          (test-user:press! "C-M-i")
          (check-equal? '("alpha" "almond") (texts))
          (check-equal? #f (completion:session-prompt (session)))
          (test-user:press! "M-n RET")
          (check-equal? "alpha" (minibuffer-test/reading:input))
          (check-equal? #f (session))
          (test-user:press! "RET")
          (check-equal? "alpha" (minibuffer-test/reading:result r)))))))

(define (prefix-region)
  (let* ([v (views:current)] [p (views:point v)] [s (editing:forward-word-position (views:buffer v) p -1)])
    (and (< s p) (completion:region s p (list greek)))))

(test "C-b inside the word keeps the session over the whole first region, and RET replaces all of it"
  (set! exits '())
  (with-region prefix-region
    (lambda ()
      (test-user:show! "alp|")
      (test-user:press! "C-M-i C-b")
      (check-equal? '("alpha" "alpine" "alphabet") (texts))
      (test-user:press! "M-n M-n RET")
      (check-equal? "alpine|" (test-user:text))
      (check-equal? '((greek "alpine" finished "alpine|")) exits))))

(test "C-f past the end of the first region ends the session"
  (with-region prefix-region
    (lambda ()
      (test-user:show! "alp|x")
      (test-user:press! "C-M-i")
      (check (session))
      (test-user:press! "C-f")
      (check-equal? #f (session)))))

(test "typing until the word is the only match keeps the session with its one row and calls no exit; SPC then ends it, still with none"
  (set! exits '())
  (with-region greek-region
    (lambda ()
      (test-user:show! "alp|")
      (test-user:press! "C-M-i")
      (test-user:type! "ine")
      (check (session))
      (check-equal? '("alpine") (texts))
      (test-user:type! " ")
      (check-equal? #f (session))
      (check-equal? '() exits))))

(test "a session with no matches holds no key, so C-n moves to the next line; C-g still ends it"
  (with-region prefix-region
    (lambda ()
      (test-user:show! "alp|\nnext")
      (test-user:press! "C-M-i")
      (test-user:type! "z")
      (check-equal? '() (texts))
      (test-user:press! "C-g")
      (check-equal? #f (session))
      (test-user:show! "alp|\nnext")
      (test-user:press! "C-M-i")
      (test-user:type! "z")
      (test-user:press! "DEL M-n")
      (check-equal? "alpha" (completion-test/sessions:selected-text (session)))
      (test-user:type! "z")
      (test-user:press! "C-n")
      (check-equal? "alpz\nnext|" (test-user:text))
      (check-equal? #f (session)))))

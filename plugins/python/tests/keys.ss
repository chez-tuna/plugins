(import (tuna) (test) (test-runner) (test-user) (options) (ask) (tables) (keys) (repeat) (views) (layout) (buffers) (document) (commands)
        (indentation) (editing) (python) (python-test scene))

;; ask's own writer reports each message, such as the Mark set of
;; C-SPC, as a warning, which would fail the file.
(options:set! ask:message-writer (lambda (text) (void)))

(define after python-test/scene:after)

(test "python:keymap binds S-TAB, C-c < and C-c > to editing's commands, and nothing else"
  (check-equal? (list (cons "S-TAB" editing:dedent-line) (cons "C-c <" editing:shift-left) (cons "C-c >" editing:shift-right))
                (keys:bindings python:keymap)))

(test "a Python buffer turns DEL's dedent on and RET's reindent off"
  (let ([b (python-test/scene:show! "x‸")])
    (check-equal? '(#t #f) (buffers:with-buffer b (list (editing:delete-backward-dedents?) (editing:electric-reindent))))))

(test "S-TAB at the end of a line's indentation moves the line to the next shallower level, from the shallowest back to the deepest"
  (check-equal? "def f():\n‸x" (after "def f():\n        ‸x" "S-TAB"))
  (check-equal? "def f():\n    x\n    ‸x\n    y" (after "def f():\n    x\n        ‸x\n    y" "S-TAB"))
  (check-equal? "def f():\n    if a:\n        if b:\n            x\n        ‸else:"
                (after "def f():\n    if a:\n        if b:\n            x\n    ‸else:" "S-TAB")))

(test "S-TAB does nothing at column 0, inside a line's text or in a string"
  (check-equal? "def f():\n‸x" (after "def f():\n‸x" "S-TAB"))
  (check-equal? "def f():\n    x‸y" (after "def f():\n    x‸y" "S-TAB"))
  (check-equal? "x = \"\"\"\n    ‸a\"\"\"" (after "x = \"\"\"\n    ‸a\"\"\"" "S-TAB")))

(test "S-TAB dedents the line of each cursor that stands at the end of its line's indentation and leaves the others"
  (check-equal? "def f():\n    x\n    ‸x\n    y‸z" (after "def f():\n    x\n        ‸x\n    y‸z" "S-TAB")))

(test "DEL at the end of a line's indentation dedents; elsewhere, or with a region, it deletes"
  (check-equal? "def f():\n‸x" (after "def f():\n        ‸x" "DEL"))
  (check-equal? "def f():\n    x‸" (after "def f():\n    xy‸" "DEL"))
  (check-equal? "def f():\n    ‸y" (after "def f():\n    ‸x\xA6;y" "DEL")))

(test "DEL dedents at each cursor that stands at the end of its line's indentation and deletes at the others"
  (check-equal? "def f():\n    x\n    ‸x\n    ‸y" (after "def f():\n    x\n        ‸x\n        ‸y" "DEL"))
  (check-equal? "def f():\n    x\n    ‸x\n    ‸" (after "def f():\n    x\n        ‸x\n    y‸" "DEL")))

(test "C-c > and C-c < move the cursor's line one step, or N columns with a count"
  (check-equal? "    x = 1‸" (after "x = 1‸" "C-c >"))
  (check-equal? "x = 1‸" (after "x = 1‸" "C-c > C-c <"))
  (check-equal? "  x = 1‸" (after "x = 1‸" "C-u 2 C-c >")))

(test "C-c > moves the region's lines a step, keeps the region, and > and < repeat"
  (let ([b (python-test/scene:show! "def f():\n‸    x\n    y\xA6;")])
    (test-user:press! "C-c >")
    (check-equal? "def f():\n        x\n        y" (document:text (buffers:document b)))
    (check (python-test/scene:mark))
    (test-user:press! "> > <")
    (check-equal? "def f():\n            x\n            y" (document:text (buffers:document b)))))

(test "C-c < refuses when a line holds less indentation than the step, and changes nothing"
  (let ([b (python-test/scene:show! "\xA6;    a = 1\n  b = 2‸")])
    (check-equal? '((editing:shift-left "can't shift all lines enough"))
                  (test-runner:shown-reports-during (lambda () (test-user:press! "C-c <"))))
    (check-equal? "    a = 1\n  b = 2" (document:text (buffers:document b)))))

(test "the shift commands move by the buffer's step"
  (let ([b (python-test/scene:show! "def f():\n  ‸x")])
    (test-user:press! "C-c >")
    (check-equal? "def f():\n    x" (document:text (buffers:document b)))))

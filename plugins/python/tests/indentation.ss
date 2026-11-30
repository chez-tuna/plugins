(import (tuna) (test) (test-user) (options) (ask) (hooks) (tables) (modes) (views) (layout) (buffers) (document)
        (indentation) (editing) (python) (python-test scene))

;; ask's own writer reports each message, such as the Mark set of
;; C-SPC, as a warning, which would fail the file.
(options:set! ask:message-writer (lambda (text) (void)))

(define after python-test/scene:after)

(define (buffer) (views:buffer (layout:selected-view)))

(define cases
  '(
    ("after a block's header, one step in" "def f():‸" "RET" "def f():\n    ‸")
    ("TAB on a body line after a header" "def f():\nx‸" "TAB" "def f():\n    x‸")
    ("the first line goes to column 0" "    ‸x = 1" "TAB" "‸x = 1")
    ("after an opening bracket that ends its line, one step past its line" "x = f(‸" "RET" "x = f(\n    ‸")
    ("the same in a block's header, def-block-scale steps" "def f(‸" "RET" "def f(\n        ‸")
    ("a later line in a header's brackets, as the line above" "def f(\n        a,‸" "RET" "def f(\n        a,\n        ‸")
    ("after a bracket followed by an item, under the item" "x = f(a,‸" "RET" "x = f(a,\n      ‸")
    ("the same in a block's header" "if (a and‸" "RET" "if (a and\n    ‸")
    ("a line after another inside the same brackets, as that line" "x = f(\n    a,‸" "RET" "x = f(\n    a,\n    ‸")
    ("a line after a nested list, as the line that opens it" "x = [\n    1,\n    [2,\n     3],‸" "RET" "x = [\n    1,\n    [2,\n     3],\n    ‸")
    ("a closing bracket whose opening ends its line, at that line's indentation" "x = f(\n    a,\n    ‸)" "TAB" "x = f(\n    a,\n‸)")
    ("a closing bracket whose opening is followed by an item, after the opening" "x = f(a,\n      b,\n‸)" "TAB" "x = f(a,\n      b,\n      ‸)")
    ("after the line that closes the brackets, as the statement" "foo(\n    a,\n    b)‸" "RET" "foo(\n    a,\n    b)\n‸")
    ("after return, one step out" "def f():\n    return x‸" "RET" "def f():\n    return x\n‸")
    ("after pass, one step out" "def f():\n    pass‸" "RET" "def f():\n    pass\n‸")
    ("after break, one step out" "for a in b:\n    if c:\n        break‸" "RET" "for a in b:\n    if c:\n        break\n    ‸")
    ("after continue, one step out" "for a in b:\n    if c:\n        continue‸" "RET" "for a in b:\n    if c:\n        continue\n    ‸")
    ("after raise, one step out" "def f():\n    raise E‸" "RET" "def f():\n    raise E\n‸")
    ("after sys.exit(1), one step out" "def f():\n    sys.exit(1)‸" "RET" "def f():\n    sys.exit(1)\n‸")
    ("after an ordinary line, as that line" "def f():\n    x = 1‸" "RET" "def f():\n    x = 1\n    ‸")
    ("after a comment line, as the comment" "def f():\n    x = 1\n  # note‸" "RET" "def f():\n    x = 1\n  # note\n  ‸")
    ("after a header with a comment after it" "def f():  # c‸" "RET" "def f():  # c\n    ‸")
    ("after a header and a comment line, the body" "def f():\n    # c\n‸x" "TAB" "def f():\n    # c\n    ‸x")
    ("else at the deepest if it may close" "if a:\n    if b:\n        x\n‸else:" "TAB" "if a:\n    if b:\n        x\n    ‸else:")
    ("except at its try" "try:\n    x\n    ‸except:" "TAB" "try:\n    x\n‸except:")
    ("finally at the except that ends the try" "try:\n    x\nexcept E:\n    y\n    ‸finally:" "TAB" "try:\n    x\nexcept E:\n    y\n‸finally:")
    ("elif at its if" "if a:\n    x\n    ‸elif b:" "TAB" "if a:\n    x\n‸elif b:")
    ("a later case at the case before it" "match x:\n    case 1:\n        y\n‸case 2:" "TAB" "match x:\n    case 1:\n        y\n    ‸case 2:")
    ("the first line after a backslash, one step in" "foo(a) + \\‸" "RET" "foo(a) + \\\n    ‸")
    ("a later line after a backslash, as the line above" "foo(a) + \\\n    b + \\‸" "RET" "foo(a) + \\\n    b + \\\n    ‸")
    ("after an assignment and a backslash, one step in" "total = a + \\‸" "RET" "total = a + \\\n    ‸")
    ("after a header's keyword and a backslash, after the keyword" "if a and \\‸" "RET" "if a and \\\n   ‸")
    ("after def and a backslash, a step past the body" "def \\‸" "RET" "def \\\n        ‸")
    ("a line starting with a dot, under the dot of the line above" "obj.method(a) \\\n‸.other()" "TAB" "obj.method(a) \\\n   ‸.other()")
    ("after a backslash on a line that closes brackets, as that line" "x = foo(a,\n        b) + \\‸" "RET" "x = foo(a,\n        b) + \\\n        ‸")
    ("a docstring line left of the docstring, to its column" "def f():\n    \"\"\"Doc.\n‸more\n    \"\"\"" "TAB" "def f():\n    \"\"\"Doc.\n    ‸more\n    \"\"\"")
    ("a docstring line right of the docstring, kept" "def f():\n    \"\"\"Doc.\n        ‸more\n    \"\"\"" "TAB" "def f():\n    \"\"\"Doc.\n        ‸more\n    \"\"\"")
    ("a line in another string, at the string's line" "x = \"\"\"\n        ‸a\n\"\"\"" "TAB" "x = \"\"\"\n‸a\n\"\"\"")
    ("RET leaves the line it ends" "if a:\n    x = 1\n    else:‸" "RET" "if a:\n    x = 1\n    else:\n        ‸")))

(for-each
  (lambda (example)
    (apply
      (lambda (name before keys expected)
        (test (string-append "RET and TAB in a Python buffer as Emacs's python-mode gives them: " name)
          (check-equal? expected (after before keys))))
      example))
  cases)

(test "python:indenter is python:mode's, and returns a line's levels, shallowest first"
  (check (eq? python:indenter (indentation:indenter python:mode)))
  (let ([b (python-test/scene:show! "def f():\n    if a:\n        if b:\n            x\n    ‸else:")])
    (check-equal? '(4 8) (python:indenter b 49))
    (check-equal? '(4 8) (indentation:levels b 49)))
  (let ([b (python-test/scene:show! "def f():\n    x = 1\n      ‸y")])
    (check-equal? '(0 4) (python:indenter b 20)))
  (check-raises (lambda (c) (and (who-condition? c) (eq? 'python:indenter (condition-who c)))) (python:indenter 'b 1)))

(test "TAB again moves a Python line to the next shallower level, and from the shallowest back to the deepest"
  (check-equal? (list "def f():\n    if a:\n        x\n        ‸" "def f():\n    if a:\n        x\n    ‸"
                      "def f():\n    if a:\n        x\n‸" "def f():\n    if a:\n        x\n        ‸")
                (map (lambda (keys) (after "def f():\n    if a:\n        x\n‸" keys))
                     '("TAB" "TAB TAB" "TAB TAB TAB" "TAB TAB TAB TAB")))
  (check-equal? (list "def f():\n    if a:\n        if b:\n            x\n    ‸else:"
                      "def f():\n    if a:\n        if b:\n            x\n        ‸else:")
                (map (lambda (keys) (after "def f():\n    if a:\n        if b:\n            x\n‸else:" keys))
                     '("TAB TAB" "TAB TAB TAB"))))

(test "def-block-scale sets the steps of a header's bracketed lines; block-paren-deeper? puts aligned ones a step deeper"
  (python-test/scene:show! "def f(‸")
  (buffers:with-buffer (buffer) (options:set-local! python:def-block-scale 1))
  (test-user:press! "RET")
  (check-equal? "def f(\n    ‸" (python-test/scene:shown))
  (python-test/scene:show! "if (a and\n‸b):")
  (buffers:with-buffer (buffer) (options:set-local! python:block-paren-deeper? #t))
  (test-user:press! "TAB")
  (check-equal? "if (a and\n        ‸b):" (python-test/scene:shown)))

(test "a Python buffer reads the step's setting unless it is guessed"
  (options:set! indentation:step 2)
  (python-test/scene:show! "x = 1‸")
  (check-equal? 2 (buffers:with-buffer (buffer) (indentation:step)))
  (python-test/scene:show! "def f():\n   x = 1‸")
  (check-equal? 3 (buffers:with-buffer (buffer) (indentation:step)))
  (options:unset! indentation:step))

(test "the step is guessed from the body of the first block whose header starts a line"
  (python-test/scene:show! "def f():\n  x = 1‸")
  (check-equal? 2 (buffers:with-buffer (buffer) (indentation:step)))
  (python-test/scene:show! "if a: x\nif b:\n   y‸")
  (check-equal? 3 (buffers:with-buffer (buffer) (indentation:step)))
  (python-test/scene:show! "def f(a,\n      b):\n   x = 1‸")
  (check-equal? 3 (buffers:with-buffer (buffer) (indentation:step)))
  (python-test/scene:show! "class A:\n    # note\n  x = 1‸")
  (check-equal? 2 (buffers:with-buffer (buffer) (indentation:step)))
  (python-test/scene:show! "x = 1‸")
  (check-equal? 4 (buffers:with-buffer (buffer) (indentation:step)))
  (python-test/scene:show! "def f():\nx = 1\nif a:\n  y‸")
  (check-equal? 4 (buffers:with-buffer (buffer) (indentation:step)))
  (python-test/scene:show! "x = 1\n  if a:\n      y‸")
  (check-equal? 4 (buffers:with-buffer (buffer) (indentation:step)))
  (check (eq? python:guessed-step (tables:ref indentation:step-guessers python:mode #f))))

(test "with guess-step? off, the step stays the setting's; indentation:guess-step guesses on demand"
  (options:set! indentation:guess-step? #f)
  (let ([b (python-test/scene:show! "def f():\n  x = 1‸")])
    (check-equal? 4 (buffers:with-buffer b (indentation:step)))
    (indentation:guess-step b)
    (check-equal? 2 (buffers:with-buffer b (indentation:step))))
  (options:unset! indentation:guess-step?))

(test "C-M-\\ over Python leaves block headers, dedenters, block enders, lines after a blank or comment line and lines in strings"
  (for-each
    (lambda (case)
      (let ([b (python-test/scene:show! (car case))])
        (test-user:press! "C-x h C-M-\\")
        (check-equal? (cadr case) (document:text (buffers:document b)))))
    '(("def f():\n    x = 1\ndef g():\n  y = 2‸" "def f():\n    x = 1\ndef g():\n    y = 2")
      ("if a:\n    if b:\n        x\nelse:\n  y‸" "if a:\n    if b:\n        x\nelse:\n    y")
      ("def f():\n    x\n      return 1‸" "def f():\n    x\n      return 1")
      ("def f():\n    x = 1\n\n  y = 2‸" "def f():\n    x = 1\n\n  y = 2")
      ("def f():\n    x = 1\n    # c\n  y‸" "def f():\n    x = 1\n    # c\n  y")
      ("x = 1\ny = \"\"\"\n   a\n  \"\"\"‸" "x = 1\ny = \"\"\"\n   a\n\"\"\"")
      ("def f():\n    \"\"\"Doc.\n  more\n    \"\"\"‸" "def f():\n    \"\"\"Doc.\n    more\n    \"\"\"")))
  (check (eq? python:region-indenter (tables:ref indentation:region-indenters python:mode #f))))

(import (tuna) (test) (test-user) (test-runner) (hooks) (options) (keys) (buffers) (views) (layout) (editing) (undo) (echo-area) (ask) (lossage)
        (minibuffer) (minibuffer-test reading) (minibuffer-test screen))

(define (asking) (minibuffer-test/reading:start! (lambda () (ask:password "Password: "))))

(define (input-element) (car (test-user:elements (test-user:screen) "minibuffer-input")))

;; The input as drawn, with | where the cursor is.
(define (drawn-input)
  (let walk ([node (input-element)])
    (cond
      [(string? node) node]
      [(and (pair? node) (symbol? (car node)))
       (let ([class (test-user:element-attribute node "class")])
         (if (and class (string=? class "cursor primary"))
             "|"
             (apply string-append
               (map walk (let ([rest (cdr node)])
                           (if (and (pair? rest) (pair? (car rest)) (eq? (caar rest) '\x40;)) (cdr rest) rest))))))]
      [else ""])))

(test "a password's characters are drawn as dots, never as the text, with the cursor between dots as between characters; RET returns the text"
  (let ([r (asking)])
    (check-equal? '("Password: ") (minibuffer-test/screen:questions))
    (test-user:type! "s3cret")
    (check-equal? "s3cret" (minibuffer-test/reading:input))
    (check-equal? "••••••|" (drawn-input))
    (test-user:press! "C-b C-b")
    (check-equal? "••••|••" (drawn-input))
    (test-user:press! "C-a")
    (check-equal? "|••••••" (drawn-input))
    (test-user:press! "RET")
    (check-equal? "s3cret" (minibuffer-test/reading:result r))))

(test "TAB shows the text and hides it again; C-u clears it"
  (let ([r (asking)])
    (test-user:type! "abc")
    (test-user:press! "TAB")
    (check-equal? "abc|" (drawn-input))
    (test-user:press! "TAB")
    (check-equal? "•••|" (drawn-input))
    (test-user:press! "C-u")
    (check-equal? "" (minibuffer-test/reading:input))
    (test-user:type! "xy")
    (test-user:press! "RET")
    (check-equal? "xy" (minibuffer-test/reading:result r))))

(test "the answer goes into no history, the input is erased as the prompt ends, and the minibuffer keeps no undo of it while asked"
  (let ([before (minibuffer:history)] [r (asking)] [ended '()])
    (let ([note (lambda (p) (set! ended (cons (minibuffer:input p) ended)))])
      (hooks:add! minibuffer:prompt-ended note)
      (test-user:type! "hunter2")
      (check-equal? '("no further undo information")
                    (map condition-message (test-runner:reports-during (lambda () (test-user:press! "C-/")))))
      (check-equal? "hunter2" (minibuffer-test/reading:input))
      (test-user:press! "RET")
      (hooks:remove! minibuffer:prompt-ended note))
    (check-equal? "hunter2" (minibuffer-test/reading:result r))
    (check-equal? '("") ended)
    (check-equal? before (minibuffer:history))
    (let ([b (car (filter minibuffer:buffer? (buffers:all)))])
      (check-equal? #f (buffers:with-buffer b (options:local? keys:secret?))))))

(test "keys typed into a password are recorded nowhere: the lossage shows neither them nor their commands"
  (test-user:show! "|ab")
  (let* ([r (asking)] [before (length (lossage:recent-keys))])
    (test-user:type! "pw")
    (test-user:press! "TAB RET")
    (check-equal? "pw" (minibuffer-test/reading:result r))
    (check-equal? before (length (lossage:recent-keys)))
    (test-user:press! "C-f")
    (check-equal? '("C-f" editing:forward-char) (list-tail (lossage:recent-keys) before))))

(test "C-g quits a password question"
  (let ([r (asking)])
    (test-user:type! "abc")
    (check-equal? 'cancelled (minibuffer-test/reading:quit! r))
    (check-equal? "Quit" (echo-area:current-message))))

(test "minibuffer:read-password checks its question"
  (check-raises (test-runner:raised-with 'minibuffer:read-password "not a string") (minibuffer:read-password 'pw)))

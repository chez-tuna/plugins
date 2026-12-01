(import (tuna) (test) (test-user) (test-runner) (hooks) (options) (modes) (buffers) (document) (views) (layout) (keys) (tables) (ui)
        (git) (git-mode) (git-status-test) (git-test repositories))

(define repo (git-status-test:sample! "repo"))

(tables:define-table keymap "Keys of the test's buffers.")

(hooks:define-hook shown-mode-hook "Called in each buffer of the mode.")

(modes:define-major-mode shown-mode (parent git-mode:mode) (lighter "Shown") (keymap keymap) (hook shown-mode-hook))

(buffers:define-kind line)

;; A buffer that shows its value on its first line, then enough lines
;; that point can stand apart from the top; "refused" fails, as git does.
(define (rebuild! b)
  (buffers:with-buffer b
    (let ([v (git-mode:value)])
      (when (equal? v "refused")
        (error 'rebuild! "refused"))
      (buffers:reconcile! b (document:token (buffers:document b) 0)
        (append (list (line '() (format "~a\n" v)))
                (map (lambda (i) (line '() (format "row ~a\n" i))) (iota 20))
                (git-mode:history-links b))))))

(define (shown-buffer) (git-mode:buffer repo "shown" shown-mode rebuild!))

(define b
  (let ([b (shown-buffer)])
    (buffers:with-buffer b (options:set-local! git-mode:value-name (lambda (v) (string-append "value " v))))
    (layout:switch-to-buffer b)
    b))

(define (text) (git-status-test:status))

(define (point-row) (git-status-test:point-line))

(define (go-to-row! n) (git-status-test:go-to! (format "row ~a" n)))

(define (show! v) (git-mode:show-value! b v) (test-user:settle))

(define (messages-during keys) (map condition-message (test-runner:reports-during (lambda () (git-status-test:press! keys)))))

(keys:bind! keymap "C-c C-b" git-mode:back)
(keys:bind! keymap "C-c C-f" git-mode:forward)
(keys:bind! keymap "b" git-mode:toggle-lock)

(test "git-mode:show-value! sets the buffer's value and refreshes it; a buffer that showed nothing records no history"
  (show! "one")
  (check-equal? "one" (car (text)))
  (check-equal? "one" (buffers:with-buffer b (git-mode:value)))
  (check (not (member "[back]" (text)))))

(test "showing another value puts the one before on the back history with its point; the [back] link ends the buffer"
  (go-to-row! 5)
  (show! "two")
  (check-equal? '("two" "[back]") (list (car (text)) (car (reverse (text))))))

(test "showing the same value again records nothing"
  (show! "two")
  (git-status-test:press! "C-c C-b")
  (check-equal? "one" (car (text)))
  (check-equal? "row 5" (point-row)))

(test "C-c C-b goes back with point where the value was left, C-c C-f forward the same way; at an end each says so"
  (check-equal? '("No previous entry in buffer's history") (messages-during "C-c C-b"))
  (check-equal? "[forward]" (car (reverse (text))))
  (go-to-row! 2)
  (git-status-test:press! "C-c C-f")
  (check-equal? "two" (car (text)))
  (check-equal? '("No next entry in buffer's history") (messages-during "C-c C-f"))
  (git-status-test:press! "C-c C-b")
  (check-equal? '("one" "row 2") (list (car (text)) (point-row))))

(test "a new value clears the forward history; both links show when both histories hold entries"
  (git-status-test:press! "C-c C-f")
  (git-status-test:press! "C-c C-b")
  (check-equal? "[forward]" (car (reverse (text))))
  (show! "three")
  (check-equal? '("No next entry in buffer's history") (messages-during "C-c C-f"))
  (show! "four")
  (git-status-test:press! "C-c C-b")
  (check-equal? '("three" "[back] [forward]") (list (car (text)) (car (reverse (text))))))

(test "the back history keeps the 30 newest entries"
  (for-each (lambda (i) (show! (format "v~a" i))) (iota 40))
  (let loop ([n 0])
    (if (null? (messages-during "C-c C-b"))
        (loop (+ n 1))
        (check-equal? 30 n)))
  (check-equal? "v9" (car (text))))

(test "a refresh that raises leaves the new value for the caller; git-mode:restore-value! puts back the value and both histories"
  (show! "kept")
  (git-status-test:press! "C-c C-b")
  (check-raises error? (git-mode:show-value! b "refused"))
  (check-equal? "refused" (buffers:with-buffer b (git-mode:value)))
  (git-mode:restore-value! b)
  (test-user:settle)
  (check-equal? "v9" (car (text)))
  (git-status-test:press! "C-c C-f")
  (check-equal? "kept" (car (text))))

(test "git-mode:set-value! changes the value with no history"
  (git-mode:set-value! b "quiet")
  (git-mode:refresh-buffer b)
  (git-status-test:press! "C-c C-b")
  (check-equal? "v9" (car (text))))

(test "toggling the lock renames the buffer with git-mode:value-name and takes away the links; the next buffer of the mode is another"
  (git-status-test:press! "b")
  (check-equal? "*shown: repo*<value v9>" (buffers:name b))
  (check (not (exists (lambda (l) (member l '("[back]" "[forward]" "[back] [forward]"))) (text))))
  (let ([other (shown-buffer)])
    (check (not (eq? other b)))
    (git-mode:show-value! other "v9")
    (layout:switch-to-buffer other)
    (git-status-test:press! "b")
    (check (not (buffers:live? other)))
    (check (eq? b (views:buffer (layout:selected-view))))))

(test "unlocking shows the unlocked buffer of the mode in its place and kills this one, or else renames it back"
  (let ([other (shown-buffer)])
    (git-mode:show-value! other "plain")
    (git-status-test:press! "b")
    (check (not (buffers:live? b)))
    (check (eq? other (views:buffer (layout:selected-view))))
    (git-status-test:press! "b")
    (git-status-test:press! "b")
    (check-equal? "*shown: repo*" (buffers:name other))))

(test "a buffer with no value cannot be locked"
  (let ([empty (git-mode:buffer (git-status-test:sample! "empty") "shown" shown-mode rebuild!)])
    (layout:switch-to-buffer empty)
    (check-equal? '("This buffer cannot be locked") (messages-during "b"))))

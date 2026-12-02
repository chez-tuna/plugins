(import (tuna) (test) (options) (saved) (buffers) (commands) (ask))

(define (raised? who message)
  (lambda (c)
    (and (who-condition? c) (eq? who (condition-who c))
         (message-condition? c) (string=? message (condition-message c)))))

(define (reader answer asked)
  (lambda (question . rest) (set-box! asked (cons question (unbox asked))) answer))

(test "until a plugin fills its reader, each question raises"
  (check-raises (raised? 'ask:file-name-reader "no reader is loaded") (ask:file-name "Find file: "))
  (check-raises (raised? 'ask:line-reader "no reader is loaded") (ask:line "Rename session to: "))
  (check-raises (raised? 'ask:number-reader "no reader is loaded") (ask:number "Columns: "))
  (check-raises (raised? 'ask:yes-or-no-reader "no reader is loaded") (ask:yes-or-no? "Exit anyway? "))
  (check-raises (raised? 'ask:y-or-n-reader "no reader is loaded") (ask:y-or-n? "Save it? "))
  (check-raises (raised? 'ask:choice-reader "no reader is loaded") (ask:choice "Action: " (list (cons "Rename" 'rename))))
  (check-raises (raised? 'ask:line-with-candidates-reader "no reader is loaded")
    (ask:line-with-candidates "Identifier: " (list "car" "cdr"))))

(test "each question calls its reader with the question and returns its answer"
  (let ([asked (box '())])
    (options:with ([ask:file-name-reader (reader "/tmp/notes.txt" asked)]
                   [ask:line-reader (reader "notes" asked)]
                   [ask:number-reader (reader 80 asked)]
                   [ask:yes-or-no-reader (reader #t asked)]
                   [ask:y-or-n-reader (reader #f asked)])
      (check-equal? "/tmp/notes.txt" (ask:file-name "Find file: "))
      (check-equal? "notes" (ask:line "Rename session to: "))
      (check-equal? 80 (ask:number "Columns: "))
      (check-equal? #t (ask:yes-or-no? "Exit anyway? "))
      (check-equal? #f (ask:y-or-n? "Save it? ")))
    (check-equal? '("Save it? " "Exit anyway? " "Columns: " "Rename session to: " "Find file: ") (unbox asked))))

(test "a line's reader gets its default, or #f"
  (options:with ([ask:line-reader (lambda (question default) (list question default))])
    (check-equal? '("Rename to: " "notes") (ask:line "Rename to: " "notes"))
    (check-equal? '("Rename to: " #f) (ask:line "Rename to: "))))

(test "a choice's reader gets the choices as given, annotated ones included, and its answer is the value picked"
  (let ([choices (list (cons "Rename" 'rename) (vector "Extract" 'extract "method"))])
    (options:with ([ask:choice-reader (lambda (question choices) (list question choices))])
      (check-equal? (list "Action: " choices) (ask:choice "Action: " choices)))
    (options:with ([ask:choice-reader (lambda (question choices) (cdr (car choices)))])
      (check-equal? 'rename (ask:choice "Action: " choices)))))

(test "a line with candidates gets its reader the candidates, a list or a procedure, and its default or #f"
  (options:with ([ask:line-with-candidates-reader list])
    (check-equal? '("Identifier: " ("car" "cdr") #f) (ask:line-with-candidates "Identifier: " (list "car" "cdr")))
    (check-equal? '("Identifier: " ("car" "cdr") "car") (ask:line-with-candidates "Identifier: " (list "car" "cdr") "car"))
    (let ([candidates (lambda (input) (list input))])
      (check-equal? (list "Identifier: " candidates #f) (ask:line-with-candidates "Identifier: " candidates)))
    (let ([candidates (list (vector "TERM" "15. Termination") "HUP")])
      (check-equal? (list "Signal: " candidates "TERM") (ask:line-with-candidates "Signal: " candidates "TERM")))))

(test "ask:file-name passes a starting folder to its reader when given one"
  (options:with ([ask:file-name-reader (lambda (question . folder) (cons question folder))])
    (check-equal? '("Copy notes.txt to: " "/home/ada/archive/") (ask:file-name "Copy notes.txt to: " "/home/ada/archive/"))
    (check-equal? '("Find file: ") (ask:file-name "Find file: "))))

(test "arguments are checked before any reader is called"
  (check-raises (raised? 'ask:y-or-n? "not a string") (ask:y-or-n? 'save))
  (check-raises (raised? 'ask:yes-or-no? "not a string") (ask:yes-or-no? 'save))
  (check-raises (raised? 'ask:number "not a string") (ask:number 'columns))
  (check-raises (raised? 'ask:line "not a string") (ask:line 'name))
  (check-raises (raised? 'ask:line "neither a string nor #f") (ask:line "Name: " 'notes))
  (check-raises (raised? 'ask:choice "not a list of choices: pairs of a label and a value, or vectors of a label, a value and an annotation")
    (ask:choice "Action: " (list 'rename)))
  (check-raises (raised? 'ask:choice "not a list of choices: pairs of a label and a value, or vectors of a label, a value and an annotation")
    (ask:choice "Action: " (list (vector "Extract" 'extract))))
  (check-raises (raised? 'ask:line-with-candidates "neither a list of candidates, strings or vectors of a label and an annotation, nor a procedure")
    (ask:line-with-candidates "Identifier: " (vector "car")))
  (check-raises (raised? 'ask:line-with-candidates "neither a list of candidates, strings or vectors of a label and an annotation, nor a procedure")
    (ask:line-with-candidates "Identifier: " (list (vector "car" 'pair))))
  (check-raises (raised? 'ask:file-name "not a string") (ask:file-name "Copy to: " 'home))
  (check-raises (raised? 'ask:file-name "not a string") (ask:file-name 'question)))

(test "with no writer set, ask:message is a warning that report writes, after which the caller goes on"
  (let* ([reported '()] [keep (lambda (next c) (set! reported (cons c reported)))])
    (advice-add! report keep)
    (check-equal? 'went-on (begin (ask:message "Copied 2 files") 'went-on))
    (advice-remove! report keep)
    (check-equal? 1 (length reported))
    (check ((raised? 'ask:message "Copied 2 files") (car reported)))
    (check (warning? (car reported)))))

(test "ask:message tells the user a text through ask:message-writer"
  (let ([told '()])
    (options:with ([ask:message-writer (lambda (text) (set! told (cons text told)))])
      (ask:message "Deleted 1 file"))
    (check-equal? '("Deleted 1 file") told))
  (check-raises (raised? 'ask:message "not a string") (ask:message 'text)))

(test "the page's commands ask through ask, whichever plugin answers"
  (load-module! '(ask-test scratch))
  (let ([scratch (buffers:make "*scratch*" "")])
    (options:with ([ask:line-reader (lambda (question default) "notes")])
      (commands:run (commands:command-named 'ask-test/scratch:rename-scratch)))
    (check-equal? "notes" (buffers:name scratch))
    (buffers:rename! scratch "*scratch*")
    (options:with ([ask:y-or-n-reader (lambda (question) #f)])
      (commands:run (commands:command-named 'ask-test/scratch:kill-scratch)))
    (check (buffers:find "*scratch*"))
    (options:with ([ask:y-or-n-reader (lambda (question) #t)])
      (commands:run (commands:command-named 'ask-test/scratch:kill-scratch)))
    (check-equal? #f (buffers:find "*scratch*"))))

(test "a password and a one-key choice ask their readers, which no plugin has filled until one loads"
  (check-raises (raised? 'ask:password-reader "no reader is loaded") (ask:password "Password: "))
  (let ([options (list (ask:option "d" "detach HEAD & delete" "--detach") (ask:option "a" "abort" #f))])
    (check-raises (raised? 'ask:multiple-choice-reader "no reader is loaded") (ask:multiple-choice "Checked out.  " options))
    (options:with ([ask:password-reader (lambda (question) (string-append question "s3cret"))]
                   [ask:multiple-choice-reader (lambda (question options) (ask:option-value (car options)))])
      (check-equal? "Password: s3cret" (ask:password "Password: "))
      (check-equal? "--detach" (ask:multiple-choice "Checked out.  " options)))
    (check-equal? '("d" "detach HEAD & delete" "--detach")
                  (list (ask:option-key (car options)) (ask:option-label (car options)) (ask:option-value (car options))))
    (check (ask:option? (car options)))
    (check-equal? #f (ask:option? "d"))))

(test "a one-key choice's options are checked: one key each, a label, no key twice"
  (check-raises (raised? 'ask:option "not a string of one character") (ask:option "dd" "detach" 1))
  (check-raises (raised? 'ask:option "not a string") (ask:option "d" 'detach 1))
  (check-raises (raised? 'ask:multiple-choice "two options share a key")
    (ask:multiple-choice "Q? " (list (ask:option "d" "one" 1) (ask:option "d" "two" 2))))
  (check-raises (raised? 'ask:multiple-choice "not a non-empty list of ask:option values") (ask:multiple-choice "Q? " '()))
  (check-raises (raised? 'ask:password "not a string") (ask:password 'pw)))

(saved:define-saved %answers '() (lambda (v) (and (list? v) (for-all string? v))))

(test "a line with a history: its reader gets the question, the text the answer starts as or #f, and the saved data of earlier answers; anything else raises"
  (check-raises (raised? 'ask:line-with-history-reader "no reader is loaded") (ask:line-with-history "Run: " "git " %answers))
  (options:with ([ask:line-with-history-reader (lambda (question initial history) (list question initial (eq? history %answers)))])
    (check-equal? '("Run: " "git " #t) (ask:line-with-history "Run: " "git " %answers))
    (check-equal? '("Run: " #f #t) (ask:line-with-history "Run: " #f %answers))
    (check-raises (raised? 'ask:line-with-history "neither a string nor #f") (ask:line-with-history "Run: " 'git %answers))
    (check-raises (raised? 'ask:line-with-history "not saved data") (ask:line-with-history "Run: " "git " '("a")))))

(test "a file name's reader gets the folder and the name to fill in when they are given, and nothing else is a name"
  (options:with ([ask:file-name-reader (case-lambda [(question) (list question)] [(question folder) (list question folder)]
                                                    [(question folder initial) (list question folder initial)])])
    (check-equal? '("Apply patch: " "/src/" "fix.patch") (ask:file-name "Apply patch: " "/src/" "fix.patch"))
    (check-equal? '("Apply patch: " "/src/" #f) (ask:file-name "Apply patch: " "/src/" #f))
    (check-raises (raised? 'ask:file-name "neither a string nor #f") (ask:file-name "Apply patch: " "/src/" 'fix))))

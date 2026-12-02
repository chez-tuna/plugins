#!tuna
(import (options) (saved))

(define (%no-reader who)
  (lambda (question . folder) (error who "no reader is loaded")))

(options:define-option file-name-reader (%no-reader 'ask:file-name-reader) procedure?
  "A procedure of a question, and optionally the folder to start in and then a file name to fill in after it or #f, that reads a file name and returns it, as Emacs's read-file-name-function.")

(options:define-option line-reader (%no-reader 'ask:line-reader) procedure?
  "A procedure of a question and a default or #f that reads a line of text and returns it, as Emacs's read-string.")

(options:define-option line-with-history-reader (%no-reader 'ask:line-with-history-reader) procedure?
  "A procedure of a question, the text the answer starts as or #f, and saved data holding earlier answers, newest first, that reads a line of text, offering those answers, adds it to them, and returns it, as Emacs's read-string with initial input and a history.")

(options:define-option choice-reader (%no-reader 'ask:choice-reader) procedure?
  "A procedure of a question and a list of choices, each a pair of a label and a value or a vector of a label, a value and an annotation, that returns the value of the choice picked, as Emacs's completing-read with a required match.")

(options:define-option line-with-candidates-reader (%no-reader 'ask:line-with-candidates-reader) procedure?
  "A procedure of a question, the candidates, each a string or a vector of a label and an annotation, and a default or #f that reads a line of text, offering the candidates, and returns it, as Emacs's completing-read without a required match.")

(options:define-option number-reader (%no-reader 'ask:number-reader) procedure?
  "A procedure of a question that reads a number and returns it, as Emacs's read-number.")

(options:define-option yes-or-no-reader (%no-reader 'ask:yes-or-no-reader) procedure?
  "A procedure of a question that asks for yes or no and returns true for yes.")

(options:define-option y-or-n-reader (%no-reader 'ask:y-or-n-reader) procedure?
  "A procedure of a question that asks for y or n and returns true for y.")

(options:define-option password-reader (%no-reader 'ask:password-reader) procedure?
  "A procedure of a question that reads a secret and returns it, showing no character typed, keeping it in no history and letting no key typed reach a key record, as Emacs's read-passwd.")

(options:define-option multiple-choice-reader (%no-reader 'ask:multiple-choice-reader) procedure?
  "A procedure of a question and a list of ask:option values that reads one key and returns the value of its option, as Emacs's read-multiple-choice.")

(options:define-option message-writer
  (lambda (text)
    (raise-continuable (condition (make-warning) (make-who-condition 'ask:message) (make-message-condition text))))
  procedure?
  "A procedure of a message's text that shows it to the user.")

(define (%check-question who question)
  (unless (string? question)
    (assertion-violation who "not a string" question)))

(define file-name
  (case-lambda
    [(question)
     (%check-question 'ask:file-name question)
     ((file-name-reader) question)]
    [(question folder)
     (%check-question 'ask:file-name question)
     (unless (string? folder)
       (assertion-violation 'ask:file-name "not a string" folder))
     ((file-name-reader) question folder)]
    [(question folder initial)
     (%check-question 'ask:file-name question)
     (unless (string? folder)
       (assertion-violation 'ask:file-name "not a string" folder))
     (unless (or (not initial) (string? initial))
       (assertion-violation 'ask:file-name "neither a string nor #f" initial))
     ((file-name-reader) question folder initial)]))

(define (%check-default who default)
  (unless (or (not default) (string? default))
    (assertion-violation who "neither a string nor #f" default)))

(define line
  (case-lambda
    [(question) (line question #f)]
    [(question default)
     (%check-question 'ask:line question)
     (%check-default 'ask:line default)
     ((line-reader) question default)]))

(define (line-with-history question initial history)
  (%check-question 'ask:line-with-history question)
  (unless (or (not initial) (string? initial))
    (assertion-violation 'ask:line-with-history "neither a string nor #f" initial))
  (unless (saved:saved? history)
    (assertion-violation 'ask:line-with-history "not saved data" history))
  ((line-with-history-reader) question initial history))

(define (%choice? c)
  (or (and (pair? c) (string? (car c)))
      (and (vector? c) (fx= (vector-length c) 3) (string? (vector-ref c 0)) (string? (vector-ref c 2)))))

(define (choice question choices)
  (%check-question 'ask:choice question)
  (unless (and (list? choices) (for-all %choice? choices))
    (assertion-violation 'ask:choice "not a list of choices: pairs of a label and a value, or vectors of a label, a value and an annotation" choices))
  ((choice-reader) question choices))

(define (%candidate? c)
  (or (string? c)
      (and (vector? c) (fx= (vector-length c) 2) (string? (vector-ref c 0)) (string? (vector-ref c 1)))))

(define line-with-candidates
  (case-lambda
    [(question candidates) (line-with-candidates question candidates #f)]
    [(question candidates default)
     (%check-question 'ask:line-with-candidates question)
     (unless (or (procedure? candidates) (and (list? candidates) (for-all %candidate? candidates)))
       (assertion-violation 'ask:line-with-candidates
         "neither a list of candidates, strings or vectors of a label and an annotation, nor a procedure" candidates))
     (%check-default 'ask:line-with-candidates default)
     ((line-with-candidates-reader) question candidates default)]))

(define (number question)
  (%check-question 'ask:number question)
  ((number-reader) question))

(define (yes-or-no? question)
  (%check-question 'ask:yes-or-no? question)
  ((yes-or-no-reader) question))

(define (y-or-n? question)
  (%check-question 'ask:y-or-n? question)
  ((y-or-n-reader) question))

(define (password question)
  (%check-question 'ask:password question)
  ((password-reader) question))

(define-record-type (%option %make-option option?)
  (sealed #t)
  (fields key label value))

(define (option key label value)
  (unless (and (string? key) (fx= (string-length key) 1))
    (assertion-violation 'ask:option "not a string of one character" key))
  (unless (string? label)
    (assertion-violation 'ask:option "not a string" label))
  (%make-option key label value))

(define (option-key option)
  (unless (option? option)
    (assertion-violation 'ask:option-key "not an ask:option" option))
  (%option-key option))

(define (option-label option)
  (unless (option? option)
    (assertion-violation 'ask:option-label "not an ask:option" option))
  (%option-label option))

(define (option-value option)
  (unless (option? option)
    (assertion-violation 'ask:option-value "not an ask:option" option))
  (%option-value option))

(define (multiple-choice question options)
  (%check-question 'ask:multiple-choice question)
  (unless (and (list? options) (pair? options) (for-all option? options))
    (assertion-violation 'ask:multiple-choice "not a non-empty list of ask:option values" options))
  (let loop ([keys (map %option-key options)])
    (when (pair? keys)
      (when (member (car keys) (cdr keys))
        (assertion-violation 'ask:multiple-choice "two options share a key" (car keys)))
      (loop (cdr keys))))
  ((multiple-choice-reader) question options))

(define (message text)
  (unless (string? text)
    (assertion-violation 'ask:message "not a string" text))
  ((message-writer) text))

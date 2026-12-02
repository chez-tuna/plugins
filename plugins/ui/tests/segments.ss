(import (tuna) (test) (test-runner) (views) (buffers) (keys) (tables) (haml) (ui))

(define (raised? who message)
  (lambda (c) (and (who-condition? c) (eq? who (condition-who c)) (equal? message (condition-message c)))))

(define (reports thunk)
  (map (lambda (c) (list (condition-who c) (condition-message c) (if (irritants-condition? c) (condition-irritants c) '())))
       (test-runner:reports-during thunk)))

(define v (views:make (buffers:make "notes" "one\n")))
(define w (views:make (buffers:make "other" "two\n")))

(ui:define-segment greeting (show (lambda (view) (string-append "hi " (buffers:name (views:buffer view))))))

(tables:define-table clicks "Clicks on a test segment.")

(ui:define-segment clickable (show (lambda (view) "click")) (keymap clicks))

(test "a segment is its name, plugin:id, as a mode is, and offers its keymap"
  (check-equal? 'test-file/ui/segments:greeting greeting)
  (check (ui:segment? greeting))
  (check (not (ui:segment? 'nothing)))
  (check-equal? #f (ui:segment-keymap greeting))
  (check (eq? clicks (ui:segment-keymap clickable))))

(test "segment-content calls the show procedure inside views:with-view of the view, with its buffer current"
  (ui:define-segment current
    (show (lambda (view) (list (eq? (views:current) view) (eq? (buffers:current) (views:buffer view))))))
  (check-equal? "hi notes" (ui:segment-content greeting v))
  (check-equal? '() (reports (lambda () (ui:segment-content greeting w))))
  (check-equal? "hi other" (ui:segment-content greeting w)))

(define failing? #t)

(ui:define-segment flaky (show (lambda (view) (if failing? (car '()) "fine"))))
(ui:define-segment number (show (lambda (view) 42)))

(test "a show procedure that raises, or returns what is not HTML, a string or #f, is reported once per view and shows #f until it shows again"
  (check-equal? (list '(car) (list number))
    (list (map car (reports (lambda () (ui:segment-content flaky v) (ui:segment-content flaky v))))
          (map car (reports (lambda () (ui:segment-content number v) (ui:segment-content number v))))))
  (check-equal? '(car) (map car (reports (lambda () (ui:segment-content flaky w)))))
  (check-equal? '(#f #f) (list (ui:segment-content flaky v) (ui:segment-content number v)))
  (check-equal? (list (list number "a show procedure returned what is not HTML, a string or #f" '(42)))
    (reports (lambda () (ui:segment-content number (views:make (buffers:make "third" ""))))))
  (set! failing? #f)
  (check-equal? "fine" (ui:segment-content flaky v))
  (set! failing? #t)
  (check-equal? '(car) (map car (reports (lambda () (ui:segment-content flaky v))))))

(define (sxml html) (cadr (html->sxml html)))

(test "segment-element draws a segment with a keymap as a button marked with it, one without as a span, in the line's class"
  (check-equal? `(span (\x40; (class "test-line-segment") (data-segment ,(symbol->string greeting))) "hi")
    (sxml (ui:segment-element greeting "test-line-segment" "hi")))
  (check-equal? `(button (\x40; (class "test-line-segment") (type "button") (tabindex "-1")
                                 (data-segment ,(symbol->string clickable)) (data-keymap ,(views:keymap-mark clicks)))
                  "click")
    (sxml (ui:segment-element clickable "test-line-segment" "click")))
  (check-equal? `(span (\x40; (class "test-line-segment") (data-segment ,(symbol->string greeting))))
    (sxml (ui:segment-element greeting "test-line-segment" #f)))
  (check-raises (raised? 'ui:segment-element "not a segment") (ui:segment-element 'nothing "c" "x"))
  (check-raises (raised? 'ui:segment-element "not a string") (ui:segment-element greeting 'c "x")))

(tables:define-table placed "A test table of segments and places.")

(test "placed-segments gives the entries whose key is a segment and whose place passes the check, in the table's order; a bad place is reported once while it stays"
  (tables:set! placed clickable 2)
  (tables:set! placed 'not-a-segment 1)
  (tables:set! placed greeting 'left)
  (check-equal? (list (list (tables:name placed) "not a place" '(left)))
    (reports (lambda () (ui:placed-segments placed real?) (ui:placed-segments placed real?))))
  (check-equal? (list (cons clickable 2)) (ui:placed-segments placed real?))
  (tables:set! placed greeting 1)
  (check-equal? (list (cons clickable 2) (cons greeting 1)) (ui:placed-segments placed real?))
  (tables:set! placed greeting 'left)
  (check-equal? 1 (length (reports (lambda () (ui:placed-segments placed real?)))))
  (check-raises (raised? 'ui:placed-segments "not a table") (ui:placed-segments 'placed real?)))

(test "define-segment checks its clauses where it is written, and its show procedure and keymap when it runs"
  (check-equal? '("a show clause is required" "clause given twice" "invalid clause")
    (map (lambda (name)
           (guard (c [(syntax-violation? c) (condition-message c)])
             (load-module! (list 'ui-test name))))
         '(segment-no-show segment-show-twice segment-unknown-clause)))
  (check-raises (raised? 'ui:define-segment "not a procedure") (load-module! '(ui-test segment-show-number)))
  (check-raises (raised? 'ui:define-segment "not a keymap or #f") (load-module! '(ui-test segment-keymap-symbol)))
  (check-raises (raised? 'ui:segment-content "not a segment") (ui:segment-content 'nothing v))
  (check-raises (raised? 'ui:segment-content "not a view") (ui:segment-content greeting 'v)))

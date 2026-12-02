#!tuna
(import (buffers) (document) (files) (layout) (views) (hooks) (commands) (diff-gutter) (test-user) (test-runner))

;; A base for each visited path the test names: fixed committed and
;; staged texts, and a stage! that keeps what it is given as the staged
;; text, as an index would. Texts are kept as bytes, since utf8->string
;; drops a byte-order mark.
(define-record-type %fixture
  (sealed #t)
  (fields (mutable committed) (mutable staged) staging? (mutable finds) (mutable stagings)))

(define %fixtures (make-hashtable string-hash string=?))

(define (%finder b)
  (let ([f (and (files:path b) (hashtable-ref %fixtures (files:path b) #f))])
    (and f
         (begin
           (%fixture-finds-set! f (+ (%fixture-finds f) 1))
           (diff-gutter:base (%fixture-committed f) (%fixture-staged f)
                             (and (%fixture-staging? f)
                                  (lambda (bytes)
                                    (%fixture-staged-set! f bytes)
                                    (%fixture-stagings-set! f (+ (%fixture-stagings f) 1)))))))))

(define (path name) (string-append (getenv "HOME") "/" name))

;; Visits NAME, holding TEXT, with COMMITTED and STAGED as its base, and
;; shows it in the selected view with point at its start.
(define visit!
  (case-lambda
    [(name text committed staged) (visit! name text committed staged #t)]
    [(name text committed staged staging?)
     (%visit! name (string->utf8 text) (and committed (string->utf8 committed)) (and staged (string->utf8 staged)) staging?
              files:visit)]))

;; As visit!, with bytes, the file read with OPEN.
(define (visit-bytes! name bytes committed staged open)
  (%visit! name bytes committed staged #t open))

(define (%visit! name bytes committed staged staging? open)
  (call-with-port (open-file-output-port (path name) (file-options no-fail)) (lambda (p) (put-bytevector p bytes)))
  (hashtable-set! %fixtures (path name) (make-%fixture committed staged staging? 0 0))
  (let ([b (open (path name))])
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) 1)
    (diff-gutter:current-hunks b)
    (test-user:settle)
    b))

(define (%fixture-of b) (hashtable-ref %fixtures (files:path b) #f))

(define (staged b) (utf8->string (%fixture-staged (%fixture-of b))))

(define (staged-bytes b) (%fixture-staged (%fixture-of b)))

(define (set-staged! b text) (%fixture-staged-set! (%fixture-of b) (string->utf8 text)))

(define (finds b) (%fixture-finds (%fixture-of b)))

(define (stagings b) (%fixture-stagings (%fixture-of b)))

(define (text b) (document:text (buffers:document b)))

(define (line-of b p) (document:line (buffers:document b) p))

;; Each hunk as its first line, counted from 1, its kind, and whether it
;; is staged; a deletion names the line after it.
(define (hunks b)
  (map (lambda (h) (list (line-of b (diff-gutter:hunk-start h)) (diff-gutter:hunk-kind h) (diff-gutter:hunk-staged? h)))
       (diff-gutter:current-hunks b)))

(define (go-to-line! b line)
  (views:set-point! (layout:selected-view) (max 1 (document:line-start (buffers:document b) line))))

(define (view-element)
  (let ([id (number->string (views:id (layout:selected-view)))])
    (find (lambda (e) (equal? id (test-user:element-attribute e "data-view")))
          (test-user:elements-with (test-user:screen) "data-view"))))

;; Each drawn line holding a mark, as its number and its mark's kind,
;; whether staged and whether hollow.
(define (marks)
  (test-user:settle)
  (fold-right
    (lambda (line acc)
      (let ([mark (test-user:elements line "diff-gutter-mark")])
        (if (pair? mark)
            (cons (list (string->number (test-user:element-attribute line "data-line"))
                        (test-user:element-attribute (car mark) "data-kind")
                        (and (test-user:element-attribute (car mark) "data-staged") #t)
                        (and (test-user:element-attribute (car mark) "data-hollow") #t))
                  acc)
            acc)))
    '()
    (filter (lambda (l) (test-user:element-attribute l "data-line")) (test-user:elements (view-element) "line"))))

(define (gutter-drawn?)
  (test-user:settle)
  (pair? (test-user:elements (view-element) "view-gutter")))

;; A command that stages or reverts pauses for its diff and its job, so
;; this waits until every command has ended.
(define %commands 0)

(define (press! keys)
  (test-user:press! keys)
  (test-runner:wait-until (lambda () (= %commands 0)))
  (test-user:settle))

(hooks:add! diff-gutter:base-finders %finder)
(hooks:add! commands:before-command (lambda (command) (set! %commands (+ %commands 1))))
(hooks:add! commands:after-command (lambda (command) (set! %commands (- %commands 1))))

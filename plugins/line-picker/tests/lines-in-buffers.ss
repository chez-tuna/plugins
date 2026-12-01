(import (tuna) (test) (test-runner) (test-user) (options) (saved) (faces) (buffers) (document) (views) (layout) (files)
        (projects) (editing) (isearch) (jump-history) (completion) (completion-list) (minibuffer) (line-picker)
        (completion-test sessions) (completion-test picking) (minibuffer-test reading) (minibuffer-test screen))

(define (home path) (string-append (getenv "HOME") "/" path))

(define (write-file! path text)
  (call-with-output-file (home path) (lambda (p) (put-string p text)) 'replace))

(mkdir (home "shop"))
(mkdir (home "elsewhere"))
(write-file! "shop/.project" "")
(write-file! "shop/zeta.txt" "zeta gamma\n")
(write-file! "shop/beta.txt" "beta one\n\n  \nbeta gamma\n")
(write-file! "shop/alpha.txt" "alpha one\nalpha gamma\n")
(write-file! "elsewhere/far.txt" "far gamma\n")
(options:set! projects:extra-root-markers '(".project"))

(define zeta (files:visit (home "shop/zeta.txt")))
(define beta (files:visit (home "shop/beta.txt")))
(define alpha (files:visit (home "shop/alpha.txt")))
(define far (files:visit (home "elsewhere/far.txt")))
(define secret (buffers:make " secret" "secret gamma\n"))
(define starred (buffers:make "*star*" "star gamma\n"))

(define (view) (layout:selected-view))

(define (place-of v)
  (let* ([b (views:buffer v)] [doc (buffers:document b)] [p (views:point v)])
    (list (buffers:name b) (document:line doc p) (document:column doc p 8))))

(define (here) (place-of (view)))

(define (go! b line column)
  (layout:switch-to-buffer b)
  (views:set-point! (view) (editing:line-position b line column)))

(define (session) (completion-test/picking:session))

;; The read asks each buffer's job for its lines, which can take more
;; than the batches a key's press waits for.
(define (rows)
  (test-runner:wait-until (lambda () (session)))
  (completion-test/picking:choices)
  (let ([s (session)])
    (map (lambda (m) (list (completion:title s m) (completion:text s m))) (completion-test/sessions:matches s))))

(define (quit!) (check-equal? '(cancelled) (completion-test/picking:quit!)))

(define (choose! keys) (completion-test/picking:press-until-ended! keys line-picker:lines-in-buffers))

(define (shown-buffers)
  (length (filter (lambda (b) (not (buffers:internal-name? (buffers:name b)))) (buffers:all))))

(test "M-s L reads the lines of the current buffer's project's buffers, each buffer a group named for it, the current buffer's first and the others by name, each from its first line, leaving out lines of white space"
  (go! zeta 1 3)
  (test-user:press! "M-s L")
  (check-equal? '(("zeta.txt" "zeta gamma") ("alpha.txt" "alpha one") ("alpha.txt" "alpha gamma") ("beta.txt" "beta one")
                  ("beta.txt" "beta gamma"))
                (rows))
  (check-equal? '("Go to line (3 buffers, Project shop): ") (minibuffer-test/screen:questions))
  (quit!))

(test "with C-u it reads every buffer that is not internal, in any project, a name starting with * after the others"
  (go! zeta 1 0)
  (let ([count (shown-buffers)])
    (test-user:press! "C-u M-s L")
    (test-user:type! "gamma")
    (check-equal? '(("zeta.txt" "zeta gamma") ("alpha.txt" "alpha gamma") ("beta.txt" "beta gamma") ("far.txt" "far gamma")
                    ("*star*" "star gamma"))
                  (rows))
    (check-equal? (list (format "Go to line (~a buffers): " count)) (minibuffer-test/screen:questions)))
  (quit!))

(test "in no project it reads every buffer that is not internal"
  (go! far 1 0)
  (let ([count (shown-buffers)])
    (test-user:press! "M-s L")
    (test-user:type! "gamma")
    (check-equal? '(("far.txt" "far gamma") ("alpha.txt" "alpha gamma") ("beta.txt" "beta gamma") ("zeta.txt" "zeta gamma")
                    ("*star*" "star gamma"))
                  (rows))
    (check-equal? (list (format "Go to line (~a buffers): " count)) (minibuffer-test/screen:questions)))
  (quit!))

(test "choosing a line of a buffer shown nowhere shows it in the selected view at the line's leftmost match, and M-, returns to the place left"
  (go! zeta 1 3)
  (test-user:press! "M-s L")
  (test-user:type! "gamma")
  (rows)
  (test-user:press! "C-n C-n")
  (choose! "RET")
  (check-equal? '("beta.txt" 4 5) (here))
  (test-user:press! "M-,")
  (check-equal? '("zeta.txt" 1 3) (here)))

(test "moving the selection to another buffer's line previews that buffer in the starting view, and a quit puts the view's buffer and point back"
  (go! zeta 1 3)
  (let ([start (view)])
    (test-user:press! "M-s L")
    (test-user:type! "alpha one")
    (check-equal? '(("alpha.txt" "alpha one")) (rows))
    (test-runner:wait-until (lambda () (equal? '("alpha.txt" 1 0) (place-of start))))
    (quit!)
    (check-equal? '("zeta.txt" 1 3) (place-of start))))

(test "each row's prefix is its line number in the shadow face, padded to the digits of its own buffer's last line"
  (write-file! "shop/long.txt" (apply string-append (map (lambda (i) (format "long ~a\n" i)) (iota 10))))
  (let ([long (files:visit (home "shop/long.txt"))])
    (go! alpha 1 0)
    (test-user:press! "M-s L")
    (test-user:type! "long 9")
    (rows)
    (let ([s (session)])
      (check-equal? (list (cons faces:shadow "10"))
                    (map (lambda (m) (completion:row-prefix s m)) (completion-test/sessions:matches s))))
    (test-user:press! "C-a C-k")
    (test-user:type! "alpha gamma")
    (rows)
    (let ([s (session)])
      (check-equal? (list (cons faces:shadow "2"))
                    (map (lambda (m) (completion:row-prefix s m)) (completion-test/sessions:matches s))))
    (quit!)
    (buffers:kill! long)))

(test "M-s L during a search ends the search and starts the read with its text"
  (go! zeta 1 0)
  (test-user:press! "C-s")
  (test-user:type! "gam")
  (test-user:press! "M-s L")
  (check-equal? (list "gam" '(("zeta.txt" "zeta gamma") ("alpha.txt" "alpha gamma") ("beta.txt" "beta gamma")) #f)
                (list (minibuffer-test/reading:input) (rows) (isearch:current (test-user:client))))
  (quit!))

(test "M-s L keeps a history of its own inputs, apart from M-s l's"
  (saved:set! line-picker:lines-in-buffers-history '())
  (saved:set! line-picker:line-history '("elsewhere"))
  (go! zeta 1 0)
  (test-user:press! "M-s L")
  (test-user:type! "alp")
  (rows)
  (choose! "RET")
  (test-user:press! "M-s L M-p")
  (check-equal? "alp" (minibuffer-test/reading:input))
  (quit!)
  (check-equal? (list '("alp") '("elsewhere")) (list (line-picker:lines-in-buffers-history) (line-picker:line-history))))

(test "line-picker:lines-in-buffers raises on what is not a buffer and a place in it"
  (go! zeta 1 0)
  (for-each
    (lambda (place)
      (check-raises assertion-violation? (views:call-with-view (view) (lambda () (line-picker:lines-in-buffers place)))))
    (list 'one (cons beta 'one) (cons 'one (cons 1 '())))))

(test "a quit after the starting buffer shrank during the read puts the view back, for M-s L and M-s l"
  (for-each
    (lambda (keys)
      (let ([shrinking (buffers:make (buffers:free-name "shrinking") "alpha one\nalpha two\nalpha three\n")])
        (layout:switch-to-buffer shrinking)
        (views:set-point! (view) 25)
        (test-user:press! keys)
        (test-runner:wait-until (lambda () (session)))
        (buffers:replace! shrinking 1 (- (document:length (buffers:document shrinking)) 1) "x\n")
        (quit!)
        (check (eq? shrinking (views:buffer (view))))
        (buffers:kill! shrinking)))
    '("C-u M-s L" "M-s l")))

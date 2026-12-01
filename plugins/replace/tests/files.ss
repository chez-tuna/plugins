(import (tuna) (test) (test-runner) (test-user) (commands) (keys) (hooks) (buffers) (document) (views) (layout) (web) (files)
        (search) (saved) (replace) (isearch-test) (replace-test) (completion-test picking) (minibuffer-test screen))

(define (home path) (string-append (getenv "HOME") "/" path))

(define (write-file! path text)
  (call-with-output-file (home path) (lambda (p) (put-string p text)) 'replace))

(define (read-file path)
  (call-with-input-file (home path) get-string-all))

;; Each test writes its files in a folder of its own, each name led by
;; the folder's, so a buffer one test leaves open neither changes what
;; the next one scans nor renames its buffers.
(define (files! folder . names-and-texts)
  (mkdir (home folder))
  (let loop ([rest names-and-texts] [paths '()])
    (if (null? rest)
        (reverse paths)
        (let ([path (string-append folder "/" folder "-" (car rest))])
          (write-file! path (cadr rest))
          (loop (cddr rest) (cons (home path) paths))))))

(define paths '())

(define replacement "y")

(define result #f)

(commands:define-command (replace-in-files)
  "Asks about the matches of x in each file of the test's paths."
  (set! result (replace:query-replace-in-files! (web:current-client) (replace:make-query "x" search:literal) replacement paths)))

(keys:bind! keys:global "C-c r" replace-in-files)

(define (start! given)
  (set! paths given)
  (set! result #f)
  (isearch-test:take-said!)
  (test-user:press! "C-c r")
  (test-runner:wait-until replace-test:session))

(define (finish! keys) (completion-test/picking:press-until-ended! keys replace-in-files))

(define (shown) (buffers:name (views:buffer (layout:selected-view))))

(define (asked) (cons (shown) (replace-test:asked)))

;; Once a file's session ends, the driver reads the next files in its
;; own task, which a key's press does not wait for. Answers typed ahead
;; are woken by the file's first question and continue only in the next
;; batch, so the question is read after they have run.
(define (asked-in! name)
  (test-runner:wait-until (lambda () (and (replace-test:session) (string=? name (shown)))))
  (test-user:settle)
  (asked))

(define (prompt-for from to) (string-append "Query replacing " from " with " to ": (? for help) "))

(define (text-of path)
  (let ([b (files:buffer-visiting path)])
    (and b (buffers:text-between (buffers:document b) 0 (document:length (buffers:document b))))))

(test "the driver asks about each match of each file holding one, in the order given, each shown in the selected view; a file with none is left unvisited, and an open buffer is used with its unsaved text"
  (let ([given (files! "t1" "a.txt" "x1 x2\n" "b.txt" "none\n" "c.txt" "x3\n")])
    (let ([c (files:visit (list-ref given 2))])
      (buffers:replace! c 3 3 " x9"))
    (start! given)
    (check-equal? (list "t1-a.txt" 2 (prompt-for "x" "y") "x") (asked))
    (test-user:press! "y y")
    (check-equal? (list "t1-c.txt" 2 (prompt-for "x" "y") "x") (asked-in! "t1-c.txt"))
    (check-equal? #f (files:buffer-visiting (list-ref given 1)))
    (test-user:press! "y")
    (check-equal? (list "t1-c.txt" 5 (prompt-for "x" "y") "x") (asked))
    (finish! "n")
    (check-equal? (list 3 "y1 y2\n" "y3 x9\n" "x1 x2\n" #f)
                  (list result (text-of (list-ref given 0)) (text-of (list-ref given 2)) (read-file "t1/t1-a.txt")
                        (replace-test:session)))
    (check-equal? '("Replaced 2 occurrences" "Replaced 1 occurrence" "Replaced 3 occurrences in 2 files")
                  (isearch-test:take-said!))))

(test "N leaves the rest of a file and asks in the next"
  (let ([given (files! "t2" "a.txt" "x1 x2\n" "c.txt" "x3 x4\n")])
    (start! given)
    (test-user:press! "N")
    (check-equal? (list "t2-c.txt" 2 (prompt-for "x" "y") "x") (asked-in! "t2-c.txt"))
    (finish! "y n")
    (check-equal? (list 1 "x1 x2\n" "y3 x4\n") (list result (text-of (car given)) (text-of (cadr given))))
    (isearch-test:take-said!)))

(test "Y replaces the current match and every remaining one in every remaining file without asking"
  (let ([given (files! "t3" "a.txt" "x1 x2 x3\n" "b.txt" "none\n" "c.txt" "x4\n" "d.txt" "x5 x6\n")])
    (start! given)
    (finish! "n Y")
    (check-equal? (list 5 "x1 y2 y3\n" "y4\n" "y5 y6\n" #f)
                  (list result (text-of (car given)) (text-of (caddr given)) (text-of (cadddr given)) (replace-test:session)))
    (check-equal? #f (files:buffer-visiting (cadr given)))
    (check-equal? "Replaced 5 occurrences in 3 files" (car (last-pair (isearch-test:take-said!))))))

(test "q ends the whole replace; a file it changed stays changed and unsaved, and the files after it are not visited"
  (let ([given (files! "t4" "a.txt" "x1 x2\n" "c.txt" "x3\n")])
    (start! given)
    (finish! "y q")
    (check-equal? (list 1 "y1 x2\n" "x1 x2\n" #f #f)
                  (list result (text-of (car given)) (read-file "t4/t4-a.txt") (files:buffer-visiting (cadr given))
                        (replace-test:session)))
    (check-equal? '("Replaced 1 occurrence") (isearch-test:take-said!))))

(test "? in a session of the driver lists Y and N with the other answers"
  (let ([given (files! "t5" "a.txt" "x1\n")])
    (start! given)
    (test-user:press! "?")
    (let ([help (isearch-test:prompt)])
      (check-equal? "y or SPC replace" (substring help 0 16))
      (check (string=? ", Y all remaining files, N next file" (substring help (- (string-length help) 36) (string-length help)))))
    (finish! "q")
    (isearch-test:take-said!)))

(buffers:define-layer locked (read-only) (sticky before))

(test "a refused edit ends the whole replace with the refusal's message"
  (let* ([given (files! "t6" "a.txt" "x1\n" "c.txt" "x2 x3\n" "d.txt" "x4\n")] [c (files:visit (cadr given))])
    (buffers:add-span! (buffers:layer c locked) 0 2 'locked)
    (start! given)
    (finish! "y y")
    (check-equal? (list 1 "y1\n" "x2 x3\n" #f) (list result (text-of (car given)) (text-of (cadr given)) (files:buffer-visiting (caddr given))))
    (check-equal? (list "Replaced 1 occurrence" "the text of t6-c.txt is read-only") (isearch-test:take-said!))))

(test "a file that cannot be read is passed over and counted at the end; a folder is passed over"
  (let ([given (files! "t7" "a.txt" "x1\n" "b.txt" "x2\n" "c.txt" "x3\n")])
    (chmod (cadr given) #o000)
    (mkdir (home "t7/t7-folder"))
    (start! (append given (list (home "t7/t7-folder"))))
    (test-user:press! "y")
    (check-equal? (list "t7-c.txt" 2 (prompt-for "x" "y") "x") (asked-in! "t7-c.txt"))
    (finish! "y")
    (check-equal? (list 2 "Replaced 2 occurrences in 2 files; could not read 1 file")
                  (list result (car (last-pair (isearch-test:take-said!)))))
    (chmod (cadr given) #o644)))

(test "query-replace-in-files! raises for arguments of the wrong kind"
  (let ([q (replace:make-query "x" search:literal)])
    (for-each
      (lambda (call)
        (check-raises assertion-violation? (call)))
      (list (lambda () (replace:query-replace-in-files! (test-user:client) "x" "y" '()))
            (lambda () (replace:query-replace-in-files! (test-user:client) q 5 '()))
            (lambda () (replace:query-replace-in-files! (test-user:client) q "y" (list 'a)))
            (lambda () (replace:query-replace-in-files! (test-user:client) q "y" "a"))))))

(test "replace:make-query with words? gives the query C-u M-% gives: whole words, a regexp inside word boundaries"
  (check-equal? search:word (search:query-style (replace:make-query "foo" search:literal #t)))
  (check-equal? (list search:regexp "\\b(?:a|b)\\b")
                (let ([q (replace:make-query "a|b" search:regexp #t)]) (list (search:query-style q) (search:query-text q))))
  (check-equal? search:literal (search:query-style (replace:make-query "foo" search:literal #f))))

(test "replace:make-query gives the query M-% gives: case by search:case-fold, a run of spaces by replace:lax-whitespace"
  (let ([q (replace:make-query "a  b" search:regexp)])
    (check-equal? (list "a  b" search:regexp (search:case-fold) 'literal)
                  (list (search:query-text q) (search:query-style q) (search:query-case q) (search:query-spaces q))))
  (isearch-test:with-setting replace:lax-whitespace #t
    (lambda () (check-equal? 'lax (search:query-spaces (replace:make-query "a b" search:literal))))))

(define pair #f)

(commands:define-command (read-a-pair)
  "Reads a pair with replace:read-pair and keeps it."
  (set! pair (call-with-values (lambda () (replace:read-pair "Swap" search:literal)) list)))

(keys:bind! keys:global "C-c p" read-a-pair)

(test "replace:read-pair reads as M-% reads, records the pair in replace:history and returns both; with nothing typed it returns the default pair"
  (isearch-test:show! "pair" "foo\n")
  (saved:set! replace:history '())
  (test-user:press! "C-c p")
  (check-equal? "Swap: " (car (minibuffer-test/screen:questions)))
  (test-user:type! "foo")
  (test-user:press! "RET")
  (check-equal? "Swap foo with: " (car (minibuffer-test/screen:questions)))
  (test-user:type! "bar")
  (completion-test/picking:press-until-ended! "RET" read-a-pair)
  (check-equal? (list '("foo" "bar") '(("foo" . "bar"))) (list pair (replace:history)))
  (test-user:press! "C-c p")
  (check-equal? "Swap (default foo → bar): " (car (minibuffer-test/screen:questions)))
  (completion-test/picking:press-until-ended! "RET" read-a-pair)
  (check-equal? '("foo" "bar") pair))

;; Files with no match between two that hold one keep the replace moving
;; between their questions long enough for a key to come in between.
(define (with-fillers! folder first last)
  (let ([given (files! folder "a.txt" first)])
    (append given
            (map (lambda (i)
                   (let ([path (format "~a/~a-f~4,'0d.txt" folder folder i)])
                     (write-file! path "none\n")
                     (home path)))
                 (iota 200))
            (let ([z (format "~a/~a-z.txt" folder folder)]) (write-file! z last) (list (home z))))))

(test "a key typed while the replace moves to the next file waits for that file's first question and answers it, touching no buffer"
  (let ([given (with-fillers! "t8" "x1\n" "x2 x3\n")])
    (start! given)
    (test-user:press! "y")
    (check-equal? #f (replace-test:session))
    (test-user:press! "q")
    (test-runner:wait-until (lambda () result))
    (check-equal? (list "y1\n" "x2 x3\n" #f) (list (text-of (car given)) (text-of (car (last-pair given))) (replace-test:session)))
    (isearch-test:take-said!)))

(test "answers typed ahead across a move answer the next questions in the order typed"
  (let ([given (with-fillers! "t9" "x1\n" "x2 x3 x4\n")])
    (start! given)
    (test-user:press! "y")
    (check-equal? #f (replace-test:session))
    (test-user:press! "n y")
    (check-equal? (list "t9-z.txt" 8 (prompt-for "x" "y") "x") (asked-in! "t9-z.txt"))
    (finish! "q")
    (check-equal? (list "y1\n" "x2 y3 x4\n") (list (text-of (car given)) (text-of (car (last-pair given)))))
    (isearch-test:take-said!)))

(test "while the replace moves, its prompt names the file it reads"
  (let* ([given (with-fillers! "t10" "x1\n" "x2\n")] [seen '()]
         [note (lambda (b) (set! seen (cons (isearch-test:prompt) seen)))])
    (hooks:add! files:after-temporary-visit note)
    (start! given)
    (test-user:press! "y")
    (asked-in! "t10-z.txt")
    (hooks:remove! files:after-temporary-visit note)
    (check-equal? '("Scanning file ~/t10/t10-a.txt..." "Scanning file ~/t10/t10-f0000.txt...") (list-head (reverse seen) 2))
    (finish! "q")
    (isearch-test:take-said!)))

(test "a key bound in neither answer keymap, typed while the replace moves, ends the replace and runs"
  (let ([given (with-fillers! "t11" "ax1\n" "x2\n")])
    (start! given)
    (test-user:press! "y")
    (check-equal? #f (replace-test:session))
    (test-user:press! "C-a")
    (test-runner:wait-until (lambda () result))
    (check-equal? (list "ay1\n" #f #f 1)
                  (list (text-of (car given)) (files:buffer-visiting (car (last-pair given))) (replace-test:session)
                        (views:point (layout:selected-view))))
    (isearch-test:take-said!)))

(test "C-g while the replace moves ends it and visits nothing more"
  (let ([given (with-fillers! "t12" "x1\n" "x2\n")])
    (start! given)
    (test-user:press! "y")
    (check-equal? #f (replace-test:session))
    (check (isearch-test:cancelling! "C-g"))
    (check-equal? (list "y1\n" #f #f)
                  (list (text-of (car given)) (files:buffer-visiting (car (last-pair given))) (replace-test:session)))
    (isearch-test:take-said!)))

(test "after Y the replace asks nothing more and keeps the view: it replaces every remaining file, and a key typed meanwhile acts where the user is"
  (let* ([first (files! "t13" "a.txt" "ax1 x2\n")]
         [fill (lambda (from) (map (lambda (i)
                                     (let ([path (format "t13/t13-~a~4,'0d.txt" from i)]) (write-file! path "none\n") (home path)))
                                   (iota 200)))]
         [c (begin (write-file! "t13/t13-c.txt" "x3\n") (home "t13/t13-c.txt"))]
         [d (begin (write-file! "t13/t13-d.txt" "x4\n") (home "t13/t13-d.txt"))]
         [given (append first (fill "f") (list c) (fill "g") (list d))])
    (start! given)
    (test-user:press! "Y")
    (test-user:press! "C-a")
    (test-runner:wait-until (lambda () result))
    (check-equal? (list 4 "ay1 y2\n" "y3\n" "y4\n" "t13-a.txt" 1)
                  (list result (text-of (car given)) (text-of c) (text-of d) (shown) (views:point (layout:selected-view))))
    (check-equal? "Replaced 4 occurrences in 3 files" (car (last-pair (isearch-test:take-said!))))))

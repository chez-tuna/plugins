(import (tuna) (test) (test-runner) (test-user) (options) (ask) (buffers) (document) (files) (layout) (views) (editing)
        (diff-gutter) (diff-gutter-test))

(options:set! ask:message-writer (lambda (text) (void)))

(define (joined . parts)
  (let-values ([(out extract) (open-bytevector-output-port)])
    (for-each (lambda (b) (put-bytevector out b)) parts)
    (extract)))

(define (end-of-line! b line)
  (let ([doc (buffers:document b)])
    (views:set-point! (layout:selected-view) (- (document:line-start doc (+ line 1)) 1))))

(define (save! b) (files:save-buffer b) (diff-gutter:current-hunks b))

;; A NUL on line 1 and UTF-8's é on line 3: read literally, é is two
;; characters, as its two bytes.
(define literal-bytes (joined (string->utf8 "L1") #vu8(0) (string->utf8 "\nL2\ncafé au lait\nL4\n")))

(test "a buffer read literally compares with its base byte for byte: once a save attaches the gutter, only the edited line is a hunk"
  (let ([b (diff-gutter-test:visit-bytes! "literal.dat" literal-bytes literal-bytes literal-bytes files:visit-literally)])
    (buffers:replace! b 1 1 "x")
    (save! b)
    (check-equal? '((1 changed #f)) (diff-gutter-test:hunks b))))

(test "C-x v S in a buffer read literally stages the file's bytes for the line, not their characters encoded as UTF-8"
  (let ([b (files:buffer-visiting (diff-gutter-test:path "literal.dat"))])
    (end-of-line! b 3)
    (buffers:replace! b (views:point (layout:selected-view)) (views:point (layout:selected-view)) "x")
    (diff-gutter-test:hunks b)
    (diff-gutter-test:press! "C-x v S")
    (check (bytevector=? (joined (string->utf8 "L1") #vu8(0) (string->utf8 "\nL2\ncafé au laitx\nL4\n"))
                         (diff-gutter-test:staged-bytes b)))))

(test "diff-gutter:current-hunks returns when the base is not text: the failure is reported, the buffer keeps no hunks, and an edit starts no diff"
  (let ([reports (test-runner:reports-during
                   (lambda ()
                     (diff-gutter-test:visit-bytes! "converted.txt" (string->utf8 "caf\xE9;\n") (make-bytevector 150000 #xE9) #f files:visit)))])
    (check-equal? '("more than 100000 bytes are not UTF-8, so the bytes are not text") (map condition-message reports))
    (let ([b (files:buffer-visiting (diff-gutter-test:path "converted.txt"))])
      (check-equal? '() (diff-gutter-test:hunks b))
      (buffers:replace! b 1 1 "x")
      (check-equal? '() (diff-gutter-test:hunks b)))))

(test "a binary read literally, with itself as its base, diffs after a save without reaching the decoder's limit"
  (let* ([bytes (let ([v (make-bytevector 2000000)])
                  (do ([i 0 (+ i 1)]) ((= i 2000000) v) (bytevector-u8-set! v i (fxand (fx* i 7919) 255))))]
         [b (diff-gutter-test:visit-bytes! "program" bytes bytes bytes files:visit-literally)])
    (buffers:replace! b 1 1 "x")
    (check-equal? '() (map condition-message (test-runner:reports-during (lambda () (save! b)))))
    (check-equal? '((1 changed #f)) (diff-gutter-test:hunks b))))

(test "C-x v S in a buffer with CR LF ends whose staged text has LF ends changes only the hunk's lines there"
  (let ([b (diff-gutter-test:visit! "ends.txt" "a\r\nb\r\nc\r\n" "a\nb\nc\n" "a\nb\nc\n")])
    (end-of-line! b 2)
    (buffers:replace! b (views:point (layout:selected-view)) (views:point (layout:selected-view)) "X")
    (diff-gutter-test:hunks b)
    (diff-gutter-test:press! "C-x v S")
    (check-equal? "a\nbX\nc\n" (diff-gutter-test:staged b))))

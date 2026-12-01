(import (tuna) (test) (buffers) (document) (search) (search-test))

(define forward search-test:forward)
(define backward search-test:backward)
(define find-in search-test:find-in)

;; A file's bytes that are not UTF-8 come into its buffer as raw-byte
;; atoms, each one byte of the document, as files reads them.
(define (bytes-buffer name bytes)
  (buffers:make (buffers:free-name name)
                (document:replace (document:from-datum '(buffers:text ())) 1 1 (document:from-utf8 bytes))))

(define b (bytes-buffer "raw" (bytevector #xff #xfe #x00 #x41 #xc3 #x28 #x7a #x7a #x0a)))

(test "a match after bytes that are not UTF-8 is found at its place, forward and backward"
  (check-equal? '(7 9 "zz") (find-in b (search:make-query "zz" search:literal) 0 forward))
  (check-equal? '(7 9 "zz") (find-in b (search:make-query "zz" search:literal) (search-test:end-of b) backward)))

(test "a raw byte's text, U+FFFD, is a character a pattern matches, inside the match"
  (check-equal? (list 4 7 "A\xFFFD;(") (find-in b (search:make-query "A.\\(" search:regexp) 0 forward)))

(test "a scan of a buffer with raw bytes finds every match"
  (check-equal? '((7 8 "z") (8 9 "z"))
                (search-test:scan-spans b (search-test:scanned b (search:make-query "z" search:literal)))))

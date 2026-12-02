(import (tuna) (test) (buffers) (document) (files) (files disk) (files-test))

(define (joined . parts)
  (let-values ([(out extract) (open-bytevector-output-port)])
    (for-each (lambda (b) (put-bytevector out b)) parts)
    (extract)))

(define (round-trip bytes)
  (let-values ([(doc format) (decode-bytes bytes)])
    (encode-document doc format)))

(define (decoded-text bytes)
  (let-values ([(doc format) (decode-bytes bytes)]) (document:text doc)))

(test "decode-bytes then encode-document gives the bytes back, for a mark, CR LF ends, mixed ends and bytes that are not UTF-8"
  (for-each
    (lambda (bytes) (check-equal? bytes (round-trip bytes)))
    (list (string->utf8 "one\ntwo\n")
          (joined #vu8(#xEF #xBB #xBF) (string->utf8 "marked\n"))
          (string->utf8 "one\r\ntwo\r\n")
          (string->utf8 "one\r\ntwo\nthree\r\n")
          (joined (string->utf8 "caf") #vu8(#xE9) (string->utf8 "\r\n"))
          (make-bytevector 0))))

(test "decode-bytes reads text as a visit does: the mark dropped, CR LF read as line breaks only when every line has them"
  (check-equal? "marked\n" (decoded-text (joined #vu8(#xEF #xBB #xBF) (string->utf8 "marked\n"))))
  (check-equal? "one\ntwo\n" (decoded-text (string->utf8 "one\r\ntwo\r\n")))
  (check-equal? "one\r\ntwo\n" (decoded-text (string->utf8 "one\r\ntwo\n")))
  (let-values ([(doc format) (decode-bytes (string->utf8 "one\r\ntwo\r\n"))])
    (check (text-format? format))
    (check-equal? '(#f #t) (list (text-format-bom? format) (text-format-crlf? format)))))

(test "files:text-format is the format a file buffer was read with, and a new file's is plain"
  (files-test:write-bytes! "~/crlf.txt" (joined #vu8(#xEF #xBB #xBF) (string->utf8 "a\r\nb\r\n")))
  (let ([format (files:text-format (files:visit "~/crlf.txt"))])
    (check-equal? '(#t #t) (list (text-format-bom? format) (text-format-crlf? format))))
  (let ([format (files:text-format (files:visit "~/fresh.txt"))])
    (check-equal? '(#f #f) (list (text-format-bom? format) (text-format-crlf? format))))
  (check-raises assertion-violation? (files:text-format (buffers:make "plain" "x"))))

(test "decode-bytes in a literal buffer's format reads each byte as one character, past document:from-utf8's limit, and encode-document gives the bytes back"
  (files-test:write-bytes! "~/literal.bin" #vu8(0 1))
  (let* ([literal (files:text-format (files:visit-literally "~/literal.bin"))]
         [bytes (joined (string->utf8 "caf\xE9;\r\n") (make-bytevector 200000 #xFF))])
    (let-values ([(doc format) (decode-bytes bytes literal)])
      (check-equal? (list 200007 #t) (list (string-length (document:text doc)) (text-format-literal? format)))
      (check-equal? (string #\c #\a #\f #\xC3 #\xA9 #\return #\newline) (document:text doc 1 8))
      (check (bytevector=? bytes (encode-document doc format))))))

(test "decode-bytes in a text format reads the mark and line ends of the bytes it is given, whatever the format's, so each version encodes back to its own bytes"
  (let-values ([(doc crlf) (decode-bytes (string->utf8 "a\r\nb\r\n"))])
    (let-values ([(doc format) (decode-bytes (string->utf8 "a\nb\n") crlf)])
      (check-equal? '(#f #f "a\nb\n") (list (text-format-crlf? format) (text-format-literal? format) (document:text doc)))))
  (check-raises assertion-violation? (decode-bytes #vu8(97) 'literal)))

(define (document-of text) (let-values ([(doc format) (decode-bytes (string->utf8 text))]) doc))

(test "line-hunks gives each changed run of lines as old start and end, new start and end, counted from 0"
  (check-equal? '((1 2 1 2) (3 3 3 4)) (line-hunks (document-of "a\nb\nc\n") (document-of "a\nB\nc\nd\n")))
  (check-equal? '() (line-hunks (document-of "same\n") (document-of "same\n")))
  (check-equal? '((0 1 0 1)) (line-hunks (document-of "last") (document-of "last\n"))))

(test "lines that differ only in their middle are told apart"
  (let ([line (lambda (i) (string-append (make-string 40 #\a) (number->string i) (make-string 40 #\b) "\n"))])
    (check-equal? '((1 2 1 2))
                  (line-hunks (document-of (string-append (line 1) (line 2) (line 3)))
                              (document-of (string-append (line 1) (line 9) (line 3)))))))

(test "a line holding bytes that are not UTF-8 matches only a line holding the same bytes"
  (let ([doc (lambda (b) (let-values ([(d f) (decode-bytes (joined (string->utf8 "x\nca") (bytevector b) (string->utf8 "\ny\n")))]) d))])
    (check-equal? '() (line-hunks (doc #xE9) (doc #xE9)))
    (check-equal? '((1 2 1 2)) (line-hunks (doc #xE9) (doc #xE8)))))

(test "new-line maps a line past the changes before it; a line inside a change keeps its place there and says so"
  (let ([hunks (line-hunks (document-of "a\nb\nc\nd\n") (document-of "a\nX\nY\nZ\nc\nd\n"))])
    (check-equal? '(0 #f) (call-with-values (lambda () (new-line hunks 0)) list))
    (check-equal? '(1 #t) (call-with-values (lambda () (new-line hunks 1)) list))
    (check-equal? '(5 #f) (call-with-values (lambda () (new-line hunks 3)) list))))

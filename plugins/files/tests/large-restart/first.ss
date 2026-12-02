(import (tuna) (options) (ask) (files) (files-test session))

(define keys '("y" "l" "n" "l"))

(options:set! ask:multiple-choice-reader
  (lambda (question options)
    (let ([key (car keys)])
      (set! keys (cdr keys))
      (files-test/session:note! (string-append "asked: " question key))
      (ask:option-value (find (lambda (o) (string=? (ask:option-key o) key)) options)))))

(for-each
  (lambda (name)
    (guard (c [(files:canceled-condition? c) (files-test/session:note! (string-append "refused: " name))])
      (files:visit (files-test/session:home-path name))))
  '("big.log" "blob.bin" "turned.txt" "refused.bin" "gone.bin"))

(exit)

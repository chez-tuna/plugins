(import (tuna) (test-runner) (options) (ask) (document) (buffers) (files) (files disk) (files-test session))

(define said '())

(options:set! ask:multiple-choice-reader
  (lambda (question options)
    (files-test/session:note! (string-append "asked: " question))
    (ask:option-value (car options))))

(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(test-runner:wait-until (lambda () (and (= 2 (length (files:buffers))) (= 2 (length said)))))

(for-each (lambda (text) (files-test/session:note! (string-append "said: " text))) (reverse said))

(for-each
  (lambda (b)
    (files-test/session:note!
      (format "open: ~a ~a ~a" (buffers:name b) (if (text-format-literal? (files:text-format b)) "literally" "as text")
              (string-length (document:text (buffers:document b))))))
  (files:buffers))

(exit)

(import (tuna) (test) (voice transcript))

(define (clean text last?) (call-with-values (lambda () (clean-text text last?)) list))

(test "a language tag goes with the space before it, wherever it is in a piece"
  (check-equal? '(" J." "") (clean " J. <en-US>" #f))
  (check-equal? '(" Sam. Thanks" "") (clean " Sam. <en-US> Thanks" #f))
  (check-equal? '("" "") (clean "<en-US>" #f)))

(test "a piece that ends inside a tag, or in a space, holds that end back for the next"
  (check-equal? '(" notes." " <en") (clean " notes. <en" #f))
  (check-equal? '(" x" " ") (clean " x " #f))
  (check-equal? '(" x" "") (clean " x " #t)))

(test "text that is no tag stays"
  (check-equal? '(" a < b" "") (clean " a < b" #f))
  (check-equal? '(" <a b>" "") (clean " <a b>" #f))
  (check-equal? '("-US> Hi" "") (clean "-US> Hi" #f)))

(test "transcribe emits each feed's clean text, then what finish gives, and ends after end"
  (let ([messages (list '(audio . " Dear Sam. <e") '(audio . "n-US>") '(audio . " New li") '(audio . "ne. ") 'ignored 'end)]
        [emitted '()])
    (transcribe (lambda () (let ([m (car messages)]) (set! messages (cdr messages)) m))
                (lambda (v) (set! emitted (cons v emitted)))
                (lambda (text) text)
                (lambda () " <en-US>"))
    (check-equal? '((text . " Dear Sam.") (text . " New li") (text . "ne.")) (reverse emitted))
    (check-equal? '() messages)))

(import (saved) (tuna) (test) (test-runner) (hooks) (options) (document) (buffers) (kill-ring))

(define saved-file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(kill-ring) 'texts)))

(define (saved-texts) (and (file-exists? saved-file) (call-with-input-file saved-file read)))

(define (ring-texts)
  (map (lambda (entry) (map (lambda (kill) (kill-ring:text (list kill))) entry)) (kill-ring:entries)))

(define (kill-ring-advice-on-batch-ended)
  (let ([owner '(kill-ring)])
    (filter (lambda (c) (eq? (car c) owner)) (definition-changes batch-ended))))

(buffers:define-layer responses (travels) (sticky after))

(define long-a (make-string 4096 #\a))

(define saved-ring (list '("newest") '("one" "Hello") (list long-a)))

(define b (buffers:make "b" "Hello world\n"))

(buffers:add-span! (buffers:layer b responses) 1 6 'gpt)

(define one #f)

(test "the ring's text is saved after the batch that changed it: a kill as its text, but neither an entry with a kill over 4,096 characters nor the yank pointer"
  (kill-ring:push! (list long-a))
  (kill-ring:push! (list "small" (make-string 4097 #\b)))
  (kill-ring:push! (list "one" (buffers:piece b 1 6)))
  (kill-ring:push! (list "newest"))
  (set! one (kill-ring:rotate! 1))
  (check-equal? "one\nHello" (kill-ring:text one))
  (test-runner:wait-until (lambda () (equal? saved-ring (saved-texts))))
  (check-equal? saved-ring (saved-texts)))


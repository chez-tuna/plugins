(import (tuna) (test) (test-runner) (options) (buffers) (document) (buffers-test) (only (chezscheme) bytes-allocated))

(buffers:define-layer hl)

(define (retained) (test-runner:collect-garbage) (bytes-allocated))

(define (limited limit)
  (let ([b (buffers-test:fresh "abc\n")])
    (buffers:with-buffer b (options:set-local! buffers:log-limit limit))
    b))

;; Each insert of 100 characters weighs 132: its characters and 32.
(define (insert-hundred! b) (buffers:replace! b 1 1 (make-string 100 #\x)))

(test "a log within its limit keeps every edit across batches"
  (let ([b (limited 1000)])
    (do ([i 0 (+ i 1)]) ((= i 7)) (insert-hundred! b))
    (test-runner:wait-for-batch)
    (check-equal? 7 (length (buffers:edits-since b 0)))))

(test "a batch's edits stay in the log until it ends, however many; then a log past its limit keeps its newest edits within half the limit"
  (let ([b (limited 1000)])
    (do ([i 0 (+ i 1)]) ((= i 20)) (insert-hundred! b))
    (check-equal? 20 (length (buffers:edits-since b 0)))
    (test-runner:wait-for-batch)
    (check-equal? '(#f #f 3) (list (buffers:edits-since b 0) (buffers:edits-since b 16) (length (buffers:edits-since b 17))))))

(test "readers asking for a version the log no longer holds get #f, and anchors made before still follow"
  (let* ([b (limited 1000)] [early (buffers:anchor b 3)] [after (buffers:anchor-after b 1)])
    (do ([i 0 (+ i 1)]) ((= i 20)) (insert-hundred! b))
    (test-runner:wait-for-batch)
    (check-equal? '(#f #f #f #f #f)
      (list (buffers:edits-since b 0) (buffers:map-position b 3 0) (buffers:map-position-after b 1 0)
            (buffers:document-at b 0) (buffers:set-spans! (buffers:layer b hl) 0 3 '((1 2 a)) 0)))
    (check-equal? '(2003 2001) (list (buffers:anchor-position early) (buffers:anchor-position after)))
    (check-equal? '(2003 300)
      (list (buffers:map-position b 1703 17) (- (document:length (buffers:document b)) (document:length (buffers:document-at b 17)))))))

(test "with a limit of 0 the log keeps no edit past the batch that made it"
  (let ([b (limited 0)])
    (insert-hundred! b)
    (check-equal? 1 (length (buffers:edits-since b 0)))
    (test-runner:wait-for-batch)
    (check-equal? '(#f ()) (list (buffers:edits-since b 0) (buffers:edits-since b 1)))))

(test "a document an edit replaced is collected once the log drops the edit, though no stop was looked up since"
  (let* ([b (limited 0)] [old (weak-cons (buffers:document b) '())])
    (buffers:replace! b 1 4 "xyz")
    (test-runner:wait-for-batch)
    (test-runner:wait-until (lambda () (test-runner:collect-garbage) (bwp-object? (car old))))))

(define (reading n)
  (apply string-append
    (map (lambda (i) (format "~8d  user  ~5d  S  ~a\n" (+ i n) (* i 7) (make-string 50 #\x))) (iota 1000))))

(test "a list a task rewrites while nothing else happens keeps a log within the limit"
  (let ([b (buffers:make (buffers:free-name "list") (reading 0))])
    (let ([base (retained)])
      (do ([k 1 (+ k 1)]) ((> k 400))
        (join-task
          (spawn-task
            (lambda (restore)
              (buffers:with-silent-edits b
                (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) (reading k))))))
        (test-runner:wait-for-batch))
      (check (< (- (retained) base) (* 2 1024 1024)))
      (check-equal? #f (buffers:edits-since b 0)))))

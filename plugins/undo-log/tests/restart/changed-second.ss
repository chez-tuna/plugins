(import (tuna) (test) (test-runner) (undo) (buffers) (document) (files) (undo-log-test session) (undo-log-test logs))

(define reports '())
(advice-add! report (lambda (next c) (set! reports (cons c reports))))

(define path (undo-log-test/session:home-path "d.txt"))
(test-runner:wait-until (lambda () (files:buffer-visiting path)))
(define d (files:buffer-visiting path))

(test "when the file changed outside Tuna between two starts, a new history starts, and the log of the unsaved edits is set aside with a warning"
  (test-runner:wait-until (lambda () (pair? reports)))
  (let ([stale (string-append (undo-log-test/logs:log-of path) ".stale")])
    (check-equal? (list (format "~a changed outside Tuna, so the log of its unsaved edits is set aside as ~a"
                          (files:abbreviated-path path) (files:abbreviated-path stale)))
                  (map (lambda (c) (apply format (condition-message c) (condition-irritants c))) (filter warning? reports)))
    (check (file-exists? stale)))
  (check-equal? '("changed\n" #f (0 0 (0 #f)))
    (let ([h (undo:history d)])
      (list (document:text (buffers:document d)) (buffers:modified? d)
            (cons* (car h) (cadr h) (map (lambda (s) (list (car s) (cadr s))) (cddr h))))))
  (buffers:replace! d 1 1 "new ")
  (check-equal? '(undo-history group saved at) (undo-log-test/logs:logged-kinds path 4)))

(exit)

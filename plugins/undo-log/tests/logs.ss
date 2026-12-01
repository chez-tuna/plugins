(import (tuna) (test) (test-runner) (test-user) (options) (document) (buffers) (files) (undo) (undo-log) (undo-log-test edits) (undo-log-test logs))

(options:set! undo-log:keep-log? (lambda (path) #t))

(define a-path (undo-log-test/logs:home-path "a.txt"))

(define a #f)

(define (in-a command . args) (apply undo-log-test/edits:run-in a command args))

(define (text b) (document:text (buffers:document b)))

(define (text-and-modified b) (list (text b) (buffers:modified? b)))

(test "a file buffer's log is first written once its history holds a group, after the batch, readable only by the user"
  (undo-log-test/logs:write-text! a-path "alpha\n")
  (set! a (files:visit a-path))
  (check-equal? '((0 0 (0 #f)) #f) (list (undo-log-test/edits:tree a) (buffers:modified? a)))
  (test-user:settle)
  (check (not (undo-log-test/logs:logged? a-path)))
  (in-a undo-log-test/edits:insert 1 "1 ")
  (check-equal? '(undo-history group saved at) (undo-log-test/logs:logged-kinds a-path 4))
  (in-a undo-log-test/edits:insert 1 "2 ")
  (check-equal? '(undo-history group saved at group) (undo-log-test/logs:logged-kinds a-path 5))
  (check-equal? '((#(1 () ("1 "))) (saved 0 6 3816658035) (at 1) (#(1 () ("2 "))))
    (map (lambda (r) (if (eq? (car r) 'group) (list-tail r 6) r)) (cdr (undo-log-test/logs:records a-path))))
  (check-equal? "600" (undo-log-test/logs:file-mode (undo-log-test/logs:log-of a-path))))

(test "undo and redo are logged as moves, and reaching the saved state leaves the buffer unmodified"
  (in-a undo:undo 1)
  (check (buffers:modified? a))
  (test-user:settle)
  (in-a undo:undo 1)
  (check-equal? '("alpha\n" #f) (text-and-modified a))
  (test-user:settle)
  (in-a undo:redo 1)
  (check-equal? '("1 alpha\n" #t) (text-and-modified a))
  (check-equal? '(undo-history group saved at group at at at) (undo-log-test/logs:logged-kinds a-path 8)))

(test "a save marks the saved state, and undo and redo move the buffer's modified flag around it"
  (files:save-buffer a)
  (check-equal? '((1 1 (0 #f) (1 0) (2 1)) #f "1 alpha\n") (list (undo-log-test/edits:tree a) (buffers:modified? a) (undo-log-test/logs:read-text a-path)))
  (in-a undo:undo 1)
  (check (buffers:modified? a))
  (in-a undo:redo 1)
  (check (not (buffers:modified? a))))

(test "an edit after a save is logged after the saved state, and undo past it goes on to the edits before"
  (in-a undo-log-test/edits:insert 1 "3 ")
  (check-equal? '("3 1 alpha\n" #t (3 1 (0 #f) (1 0) (2 1) (3 1))) (list (text a) (buffers:modified? a) (undo-log-test/edits:tree a)))
  (in-a undo:undo 1)
  (check-equal? '("1 alpha\n" #f) (text-and-modified a))
  (in-a undo:redo 1)
  (check-equal? '("3 1 alpha\n" #t) (text-and-modified a)))

(test "killing a file buffer moves its log to the saved state: the next visit opens at the file's text, the edits a redo away, saying nothing"
  (buffers:kill! a)
  (undo-log-test/edits:take-said!)
  (set! a (files:visit a-path))
  (check-equal? '("1 alpha\n" #f 1) (list (text a) (buffers:modified? a) (car (undo-log-test/edits:tree a))))
  (check-equal? '() (undo-log-test/edits:take-said!))
  (in-a undo:redo 1)
  (check-equal? '("3 1 alpha\n" #t) (text-and-modified a)))

(test "a file changed outside Tuna whose log held no unsaved edits starts a new history quietly"
  (files:save-buffer a)
  (undo-log-test/logs:write-text! a-path "again\n")
  (buffers:kill! a)
  (check-equal? '() (test-runner:reports-during (lambda () (set! a (files:visit a-path)))))
  (check-equal? '("again\n" (0 0 (0 #f))) (list (text a) (undo-log-test/edits:tree a))))

(test "edits undone to the saved state and one redone leave the buffer modified at that edit"
  (in-a undo-log-test/edits:insert 1 "x ")
  (in-a undo-log-test/edits:insert 1 "y ")
  (in-a undo:undo 2)
  (check-equal? '("again\n" #f) (text-and-modified a))
  (in-a undo:redo 1)
  (check-equal? '("x again\n" #t (1 0 (0 #f) (1 0) (2 1))) (list (text a) (buffers:modified? a) (undo-log-test/edits:tree a))))

(test "a revert is one group"
  (undo-log-test/logs:write-text! a-path "reverted\n")
  (files:revert-from-file a)
  (check-equal? '("reverted\n" #f (3 3 (0 #f) (1 0) (2 1) (3 1))) (list (text a) (buffers:modified? a) (undo-log-test/edits:tree a)))
  (in-a undo:undo 1)
  (check-equal? '("x again\n" #t) (text-and-modified a))
  (in-a undo:redo 1))

(test "writing to another file starts a log there with the whole history"
  (let ([b-path (undo-log-test/logs:home-path "b.txt")])
    (files:write-file b-path a)
    (check-equal? (list b-path '(3 3 (0 #f) (1 0) (2 1) (3 1))) (list (files:path a) (undo-log-test/edits:tree a)))
    (check-equal? '(undo-history group group group saved saved at) (undo-log-test/logs:logged-kinds b-path 7))
    (in-a undo:undo 1)
    (check (buffers:modified? a))))

(test "a buffer with an undo limit of 0 keeps no log, and its log is deleted"
  (let ([b-path (undo-log-test/logs:home-path "b.txt")])
    (buffers:with-buffer a (options:set-local! undo:limit 0))
    (in-a undo-log-test/edits:insert 1 "z ")
    (test-runner:wait-until (lambda () (not (undo-log-test/logs:logged? b-path))))
    (check (not (undo-log-test/logs:logged? b-path)))))

(test "a file that undo-log:keep-log? refuses keeps no log"
  (let ([g-path (undo-log-test/logs:home-path "secret.gpg")])
    (options:with ([undo-log:keep-log? (lambda (path) (not (string=? (path-extension path) "gpg")))])
      (undo-log-test/logs:write-text! g-path "s\n")
      (let ([g (files:visit g-path)])
        (undo-log-test/edits:run-in g undo-log-test/edits:insert 1 "t")
        (test-user:settle)
        (check-equal? '(1 0 (0 #f) (1 0)) (undo-log-test/edits:tree g))
        (check (not (undo-log-test/logs:logged? g-path)))))))

(define c-path (undo-log-test/logs:home-path "c.txt"))

(define c #f)

(define (in-c command . args) (apply undo-log-test/edits:run-in c command args))

(test "a second file buffer keeps a log of its own"
  (undo-log-test/logs:write-text! c-path "gamma\n")
  (set! c (files:visit c-path))
  (in-c undo-log-test/edits:insert 1 "1 ")
  (check-equal? '(undo-history group saved at) (undo-log-test/logs:logged-kinds c-path 4)))

(test "setting the undo limit to 0 in the batch that made an edit deletes the log after that edit's record is written"
  (in-c undo-log-test/edits:insert 1 "2 ")
  (check-equal? '(undo-history group saved at group) (undo-log-test/logs:logged-kinds c-path 5))
  (buffers:replace! c 1 1 "3 ")
  (buffers:with-buffer c (options:set-local! undo:limit 0))
  (test-runner:wait-until (lambda () (not (undo-log-test/logs:logged? c-path))))
  (check (not (undo-log-test/logs:logged? c-path))))

(test "a log another version of Tuna wrote is set aside whole, beside an earlier one set aside, with a warning naming the file, and the file opens as it is"
  (let* ([d-path (undo-log-test/logs:home-path "d.txt")] [file (undo-log-test/logs:log-of d-path)]
         [earlier (string-append file ".stale")] [aside (string-append file ".2.stale")]
         [old "(undo-history 1 0 7 0)\n(group 1 0 0 () #(1 () (\"x\")))\n(at 1)\n"])
    (undo-log-test/logs:write-text! d-path "delta\n")
    (undo-log-test/logs:write-text! file old)
    (undo-log-test/logs:write-text! earlier "earlier\n")
    (let* ([d #f] [reports (test-runner:reports-during (lambda () (set! d (files:visit d-path))) 1)])
      (check-equal? (list (format "the log of edits to ~a is from another version of Tuna, so it is set aside as ~a"
                                  (files:abbreviated-path d-path) (files:abbreviated-path aside)))
                    (map (lambda (c) (apply format (condition-message c) (condition-irritants c))) (filter warning? reports)))
      (check-equal? '("delta\n" #f) (text-and-modified d)))
    (check-equal? (list old "earlier\n") (map undo-log-test/logs:read-text (list aside earlier)))))


(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (ask) (commands) (ending) (document) (buffers) (files)
        (undo) (undo-log) (undo-log-test edits) (undo-log-test logs))

(define (real-folder folder) (parameterize ([current-directory folder]) (current-directory)))

(test "undo-log:keep-log? chooses the files whose buffers keep a log, and by default refuses those in a temporary folder, by its name or its real path"
  (options:with ([undo-log:keep-log? (lambda (path) (not (string=? (path-extension path) "gpg")))])
    (check-equal? '(#f #t) (map (undo-log:keep-log?) '("/home/me/notes.gpg" "/home/me/notes.txt"))))
  (let ([keep? (options:default undo-log:keep-log?)])
    (check-equal? '(#f #f #t #t)
      (map keep? (list "/tmp/a.txt" (string-append (real-folder "/tmp") "/a.txt") "/home/me/a.txt" "/tmpfile")))
    (when (getenv "TMPDIR")
      (check-equal? #f (keep? (string-append (real-folder (getenv "TMPDIR")) "/a.txt"))))
    (when (file-directory? "/dev/shm")
      (check-equal? #f (keep? "/dev/shm/a")))))

(options:set! undo-log:keep-log? (lambda (path) #t))

(define (kept? b) (exists (lambda (entry) (entry b)) (hooks:entries files:unsaved-kept)))

(define (visited name text)
  (let ([path (undo-log-test/logs:home-path name)])
    (undo-log-test/logs:write-text! path text)
    (files:visit path)))

(define r-path (undo-log-test/logs:home-path "r.txt"))

(define r (visited "r.txt" "rules\n"))

(test "a log holds each edit group and each save"
  (undo-log-test/edits:run-in r undo-log-test/edits:insert 1 "1 ")
  (files:save-buffer r)
  (undo-log-test/edits:run-in r undo-log-test/edits:insert 1 "2 ")
  (check-equal? '(undo-history group saved at saved group) (undo-log-test/logs:logged-kinds r-path 6)))

(define n (visited "n.txt" "no log\n"))

(buffers:with-buffer n (options:set-local! undo:limit 0))

(test "ending:exit-tuna asks only when a modified buffer keeps no log of its edits"
  (check (and (buffers:modified? r) (kept? r)))
  (buffers:replace! n 1 1 "x")
  (check (not (kept? n)))
  (let ([asked '()])
    (options:with ([ask:yes-or-no-reader (lambda (question) (set! asked (cons question asked)) #f)])
      (commands:run ending:exit-tuna))
    (check-equal? '("Modified buffers exist; exit anyway? ") asked)))

(test "a command that kills a modified file buffer asks only about one that keeps no log"
  (let ([k (visited "k.txt" "kill\n")] [asked '()])
    (undo-log-test/edits:run-in k undo-log-test/edits:insert 1 "k ")
    (check-equal? '(undo-history group saved at) (undo-log-test/logs:logged-kinds (undo-log-test/logs:home-path "k.txt") 4))
    (options:with ([ask:multiple-choice-reader (lambda (question options)
                                                  (set! asked (cons question asked))
                                                  (ask:option-value (find (lambda (o) (string=? "n" (ask:option-key o))) options)))])
      (check-equal? '(#t #f) (list (commands:run undo-log-test/edits:kill k) (commands:run undo-log-test/edits:kill n))))
    (check-equal? 1 (length asked))
    (check (buffers:live? n))))

(test "undo:forget! drops a buffer's history and so its log; the log starts again with no saved state, so the edits are not kept"
  (undo:forget! r)
  (test-runner:wait-until (lambda () (not (undo-log-test/logs:logged? r-path))))
  (undo-log-test/edits:run-in r undo-log-test/edits:insert 1 "4 ")
  (check-equal? '(undo-history group at) (undo-log-test/logs:logged-kinds r-path 3))
  (check-equal? '(#t #f #f) (list (buffers:modified? r) (cadr (undo:history r)) (kept? r))))

(test "an edit group larger than the undo limit leaves a history with no saved state, so the edits are not kept"
  (let ([l (visited "l.txt" "limit\n")])
    (buffers:with-buffer l (options:set-local! undo:limit 100))
    (let ([reports (test-runner:reports-during (lambda () (buffers:replace! l 1 1 (make-string 200 #\x)) (test-user:settle)))])
      (check-equal? '(undo:limit) (map condition-who reports)))
    (check-equal? '(#t #f #f) (list (buffers:modified? l) (cadr (undo:history l)) (kept? l)))))

(test "a silent edit that changes tokens leaves the edits unkept until the buffer is saved again"
  (let ([s (visited "s.txt" "silent\n")])
    (undo-log-test/edits:run-in s undo-log-test/edits:insert 1 "a ")
    (check-equal? '(undo-history group saved at) (undo-log-test/logs:logged-kinds (undo-log-test/logs:home-path "s.txt") 4))
    (check (kept? s))
    (buffers:with-silent-edits s (buffers:replace! s 3 3 "~"))
    (check-equal? '(#t #f) (list (buffers:modified? s) (kept? s)))
    (files:save-buffer s)
    (undo-log-test/edits:run-in s undo-log-test/edits:insert 1 "b ")
    (test-user:settle)
    (check-equal? '(#t #t) (list (buffers:modified? s) (kept? s)))))

(buffers:define-layer marks (travels))

(test "a silent edit that changes no token leaves undo's history, so the edits stay kept"
  (let ([t (visited "t.txt" "spans\n")])
    (undo-log-test/edits:run-in t undo-log-test/edits:insert 1 "a ")
    (check-equal? '(undo-history group saved at) (undo-log-test/logs:logged-kinds (undo-log-test/logs:home-path "t.txt") 4))
    (check (kept? t))
    (buffers:with-silent-edits t (buffers:add-span! (buffers:layer t marks) 3 6 'seen))
    (check-equal? (list #t #f '(1 0 (0 #f) (1 0)) #t)
      (list (buffers:modified? t) (buffers:edit-moves? (car (reverse (buffers:edits-since t 1)))) (undo-log-test/edits:tree t) (kept? t)))))

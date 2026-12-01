(import (tuna) (test) (test-runner) (processes))

(define (home-named name) (string-append (getenv "HOME") "/" name))

(define (read-lines file)
  (if (file-exists? file)
      (call-with-input-file file
        (lambda (p) (let loop () (let ([line (get-line p)]) (if (eof-object? line) '() (cons line (loop)))))))
      '()))

;; Each start ends with an exit of its own, as a user's session does.
(define (start-with home configuration)
  (test-runner:make-home! home configuration)
  (when (file-exists? (string-append home "/events")) (delete-file (string-append home "/events")))
  (let-values ([(status output errors)
                (processes:run (car (command-line)) '() ""
                  (processes:options [directory home] [environment (test-runner:home-environment home)] [separate-stderr #t]))])
    (check-equal? 0 status)
    (check-equal? "" (utf8->string errors))
    (read-lines (string-append home "/events"))))

(test "an edit made just before exit is in the log, so the next start has it back where it was, and says so"
  (check-equal? '() (start-with (home-named "restarted") "restart/first.ss"))
  (check-equal? '("said: restored unsaved edits to b.txt" "said: Undo") (start-with (home-named "restarted") "restart/second.ss")))

(test "the quit command exits without asking about a modified buffer whose log holds its edits, which the next start has back"
  (check-equal? '("said: Redo") (start-with (home-named "restarted") "restart/third.ss"))
  (check-equal? '("said: restored unsaved edits to b.txt") (start-with (home-named "restarted") "restart/fourth.ss")))

(test "after undo:forget! the log holds no saved state to rebuild the edits from, so the quit command asks before it exits"
  (check-equal? '("said: restored unsaved edits to b.txt" "asked: Modified buffers exist; exit anyway? ")
                (start-with (home-named "restarted") "restart/fifth.ss")))

(test "redo after a restart puts every cursor back where it was after the edit"
  (check-equal? '() (start-with (home-named "cursors") "restart/sixth.ss"))
  (check-equal? '("said: restored unsaved edits to b.txt" "said: Undo" "said: Redo")
                (start-with (home-named "cursors") "restart/seventh.ss")))

(define (log-in home name)
  (let ([root (string-append home "/.local/share/tuna/undo-log")])
    (string-append root "/" (car (directory-list root)) home "/" name ".ss")))

(define (bytes-of file) (call-with-port (open-file-input-port file) get-bytevector-all))

(define (write-file! file text)
  (call-with-output-file file (lambda (p) (put-string p text)) 'replace))

(test "a restart has back the edits made after a save, and undo and redo cross the saved state"
  (check-equal? '("said: Wrote ~/c.txt") (start-with (home-named "saved") "restart/saved-first.ss"))
  (check-equal? '("said: restored unsaved edits to c.txt" "said: Undo" "said: Undo" "said: Redo" "said: Redo")
                (start-with (home-named "saved") "restart/saved-second.ss")))

(test "a file changed outside Tuna between two starts starts a new history, and the log is set aside with a warning"
  (check-equal? '() (start-with (home-named "changed") "restart/changed-first.ss"))
  (write-file! (string-append (home-named "changed") "/d.txt") "changed\n")
  (check-equal? '() (start-with (home-named "changed") "restart/changed-second.ss")))

(test "a log that cannot be read is left as it is through a start that saves the file, and the start after it can read it has the edits back"
  (let ([home (home-named "unreadable")])
    (check-equal? '() (start-with home "restart/unreadable-first.ss"))
    (let* ([file (log-in home "e.txt")] [before (bytes-of file)])
      (chmod file 0)
      (check-equal? '("said: Wrote ~/e.txt") (start-with home "restart/unreadable-second.ss"))
      (chmod file #o600)
      (check-equal? before (bytes-of file))
      (write-file! (string-append home "/e.txt") "gamma\n")
      (check-equal? '("said: restored unsaved edits to e.txt") (start-with home "restart/unreadable-third.ss")))))

(test "a log written again whole gives the next start the same text and history"
  (check (for-all (lambda (e) (member e '("said: Undo" "said: Redo"))) (start-with (home-named "grown") "restart/grown-first.ss")))
  (check-equal? '("said: restored unsaved edits to grown.txt") (start-with (home-named "grown") "restart/grown-second.ss")))

(test "a log a crash cut short gives the next start what its whole records hold"
  (let ([home (home-named "torn")])
    (check-equal? '("said: Wrote ~/t.txt") (start-with home "restart/torn-first.ss"))
    (let* ([file (log-in home "t.txt")] [size (call-with-port (open-file-input-port file) port-length)])
      (call-with-port (open-file-output-port file (file-options no-fail no-truncate))
        (lambda (p) (truncate-port p (- size 3)))))
    (check-equal? '() (start-with home "restart/torn-second.ss"))))

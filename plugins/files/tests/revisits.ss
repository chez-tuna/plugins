(import (tuna) (test) (test-runner) (options) (ask) (jobs) (document) (buffers) (files) (files-test))

(files-test:write-text! "~/kept.txt" "one\n")

(define kept (files:visit "~/kept.txt"))

(test "a visit of a file already visited and unchanged on disk returns its buffer as it was, and says nothing"
  (buffers:replace! kept 1 1 "x")
  (files:save-buffer kept)
  (files-test:take-said!)
  (check (eq? kept (files:visit "~/kept.txt")))
  (check-equal? '("xone\n" #f ()) (list (files-test:text kept) (buffers:modified? kept) (files-test:take-said!))))

(test "a visit of an unmodified buffer whose file another program changed reads the file again and says so"
  (files-test:write-text! "~/kept.txt" "theirs\n")
  (check (eq? kept (files:visit "~/kept.txt")))
  (check-equal? '("theirs\n" #f ("Reverted kept.txt"))
    (list (files-test:text kept) (buffers:modified? kept) (files-test:take-said!))))

(test "a visit of a modified buffer whose file another program changed keeps the edits and says the file changed; a save then asks"
  (buffers:replace! kept 1 1 "mine ")
  (files-test:write-text! "~/kept.txt" "theirs again\n")
  (check (eq? kept (files:visit "~/kept.txt")))
  (check-equal? '("mine theirs\n" #t ("kept.txt changed on disk; unsaved edits kept"))
    (list (files-test:text kept) (buffers:modified? kept) (files-test:take-said!)))
  (options:set! ask:multiple-choice-reader (files-test:pressing "y"))
  (files:save-buffer kept)
  (check-equal? '(("~/kept.txt changed on disk since it was read; save anyway? ") "mine theirs\n")
    (list (files-test:questions) (files-test:read-text "~/kept.txt")))
  (options:unset! ask:multiple-choice-reader))

(files-test:write-text! "~/gone.txt" "gone\n")

(define gone (files:visit "~/gone.txt"))

(test "a visit of a buffer whose file was deleted shows the buffer unchanged and says the file no longer exists"
  (delete-file (files-test:expand "~/gone.txt"))
  (files-test:take-said!)
  (check (eq? gone (files:visit "~/gone.txt")))
  (check-equal? '("gone\n" #f ("File ~/gone.txt no longer exists"))
    (list (files-test:text gone) (buffers:modified? gone) (files-test:take-said!))))

(test "a save of an edited buffer whose file was deleted writes the file again, asking nothing"
  (buffers:replace! gone 1 1 "x")
  (files:save-buffer gone)
  (check-equal? '(() ("Wrote ~/gone.txt") "xgone\n")
    (list (files-test:questions) (files-test:take-said!) (files-test:read-text "~/gone.txt"))))

(test "a visit of a new file's buffer, not yet saved, says nothing more: the file was never there to go"
  (let ([fresh (files:visit "~/fresh.txt")])
    (check-equal? '("(New file)") (files-test:take-said!))
    (check (eq? fresh (files:visit "~/fresh.txt")))
    (check-equal? '() (files-test:take-said!))))

(define held '())

(define (hold-write next worker input on-result . on-end)
  (if (and (pair? input) (pair? (cdr input)) (document? (cadr input)))
      (next worker input
        (lambda (v) (set! held (append held (list (lambda () (on-result v))))))
        (lambda (ended) (set! held (append held (list (lambda () ((car on-end) ended)))))))
      (apply next worker input on-result on-end)))

(test "a visit while a save writes the file waits for the save, and says nothing of Tuna's own write"
  (buffers:replace! kept 1 1 "saved ")
  (files-test:take-said!)
  (advice-add! jobs:start hold-write)
  (let ([saving (spawn-task (lambda (restore) (files:save-buffer kept)))])
    (test-runner:wait-until (lambda () (= 2 (length held))))
    (let ([visiting (spawn-task (lambda (restore) (files:visit "~/kept.txt")))])
      (test-runner:wait-until (lambda () (memq (task-state visiting) '(paused done))))
      (advice-remove! jobs:start hold-write)
      (for-each (lambda (release) (release)) held)
      (test-runner:join saving)
      (test-runner:join visiting)))
  (check-equal? '(("Wrote ~/kept.txt") #f) (list (files-test:take-said!) (buffers:modified? kept))))

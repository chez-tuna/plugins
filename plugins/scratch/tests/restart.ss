(import (saved) (tuna) (test) (test-runner) (processes))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (made-home name configuration)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home configuration)
    home))

(test "scratch buffers outlast a restart with their names, modes, text, modified flags, points, order and undo history"
  (let ([home (made-home "restarted" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (passes "restart/second.ss" home)))

;; timeout ends itself by the signal that ended its child, which the
;; runner takes for its own kill, and the shell that waits for it says so.
(test "after a crash a scratch buffer comes back as the last batch written left it"
  (let ([home (made-home "crashed" "restart/init.ss")])
    (let-values ([(status errors) (test-runner:run-file "restart/crash-first.ss" home)])
      (check-equal? 'timed-out status)
      (check-equal? "Killed\n" errors))
    (passes "restart/crash-second.ss" home)))

(define (saved-index-file home) (string-append home "/.local/share/tuna/saved/" (saved:relative-file '(scratch) '%scratches)))

(test "after a crash that landed the log but not the saved data's modified flag, the buffer still comes back modified"
  (let ([home (made-home "crashed-early" "restart/init.ss")])
    (let-values ([(status errors) (test-runner:run-file "restart/crash-first.ss" home)])
      (check-equal? 'timed-out status))
    (let* ([file (saved-index-file home)] [index (call-with-input-file file read)])
      (call-with-output-file file
        (lambda (p) (write (map (lambda (e) (vector (vector-ref e 0) (vector-ref e 1) (vector-ref e 2) #f #f)) index) p))
        'replace))
    (passes "restart/crash-early-second.ss" home)))

(define (text-file home)
  (let* ([root (string-append home "/.local/share/tuna/scratch")] [folder (string-append root "/" (car (directory-list root)))])
    (string-append folder "/" (find (lambda (f) (string=? "txt" (path-extension f))) (directory-list folder)))))

(test "a log and a text file that disagree leave the text, with a new history and a warning"
  (let ([home (made-home "disagree" "restart/init.ss")])
    (passes "restart/disagree-first.ss" home)
    (let* ([file (text-file home)] [datum (call-with-input-file file read)])
      (call-with-output-file file (lambda (p) (write (list (car datum) 999 (caddr datum)) p)) 'replace))
    (passes "restart/disagree-second.ss" home)))

(test "with scratch:keep? false, exit deletes every kept file and empties the index, so no later start restores one"
  (let ([home (made-home "off" "restart/init.ss")])
    (passes "restart/off-first.ss" home)
    (test-runner:make-home! home "restart/off-init.ss")
    (passes "restart/off-second.ss" home)
    (let ([root (string-append home "/.local/share/tuna/scratch")])
      (check-equal? '() (directory-list (string-append root "/" (car (directory-list root))))))
    (test-runner:make-home! home "restart/init.ss")
    (passes "restart/off-third.ss" home)))

;; command-line's --eval runs in a task queued before scratch's restore,
;; so this exit comes before the restore has read anything.
(test "an exit before the restore runs keeps every kept scratch buffer for the next start"
  (let ([home (made-home "early-exit" "restart/init.ss")])
    (passes "restart/disagree-first.ss" home)
    (test-runner:make-home! home "restart/early-exit-init.ss")
    (let-values ([(status output errors)
                  (processes:run (car (command-line)) '("--eval=(exit)") ""
                    (processes:options [directory home] [environment (test-runner:home-environment home)] [separate-stderr #t]))])
      (check-equal? 0 status)
      (check-equal? "" (utf8->string errors)))
    (test-runner:make-home! home "restart/init.ss")
    (passes "restart/early-exit-second.ss" home)))


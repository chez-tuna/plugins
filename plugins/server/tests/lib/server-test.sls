#!tuna
(import (processes) (test-runner) (json))

(define (tuna) (car (command-line)))

;; A socket's path may be at most 103 bytes on macOS, where TMPDIR alone
;; takes about 50, so sockets go under a short folder of the test's own.
(define %short-folder (format "/tmp/tuna-test-~a" (get-process-id)))

(define (short-folder)
  (unless (file-directory? %short-folder) (mkdir %short-folder #o700))
  %short-folder)

(define (%remove-tree path)
  (if (and (file-directory? path) (not (file-symbolic-link? path)))
      (begin
        (for-each (lambda (name) (%remove-tree (string-append path "/" name))) (directory-list path))
        (delete-directory path))
      (delete-file path)))

;; Every Tuna a test starts finds its socket under the test's own folder,
;; not the user's runtime folder, which every test would share.
(define (use-own-runtime-folder!)
  (putenv "XDG_RUNTIME_DIR" (string-append (short-folder) "/run")))

(define (%lines text)
  (let loop ([start 0] [i 0] [lines '()])
    (cond
      [(= i (string-length text)) (reverse (if (< start i) (cons (substring text start i) lines) lines))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) lines))]
      [else (loop start (+ i 1) lines)])))

(define remote
  (case-lambda
    [(arguments) (remote arguments "")]
    [(arguments input) (remote arguments input #f)]
    [(arguments input environment)
     (let-values ([(status output errors)
                   (processes:run (tuna) (cons "--remote" arguments) input
                     (processes:options [separate-stderr #t] [environment environment]))])
       (values status (utf8->string output) (utf8->string errors)))]))

(define (raw-client path script)
  (let ([script-file (string-append (path-parent (module-file '(server-test))) "/raw-client.ss")])
    (let-values ([(status output errors)
                  (processes:run (tuna) (list "--script" script-file (test-runner:roots-file) path)
                    (apply string-append (map (lambda (line) (string-append line "\n")) script))
                    (processes:options [separate-stderr #t]))])
      (unless (eqv? status 0)
        (errorf 'server-test:raw-client "the client exited with ~a: ~a" status (utf8->string errors)))
      (map string->json (%lines (utf8->string output))))))

(define (ref object . keys)
  (fold-left (lambda (o key) (let ([entry (and (list? o) (assoc key o))]) (and entry (cdr entry)))) object keys))

(define (read-file path) (call-with-input-file path read))

;; The configuration writes the address once the server listens.
(define (start-tuna! home configuration)
  (test-runner:make-home! home configuration)
  (let ([p (processes:start (tuna) '() (lambda (bytes end) (void)) (lambda (status) (void))
             (processes:options [directory home] [environment (test-runner:home-environment home)]))])
    (test-runner:wait-until (lambda () (file-exists? (string-append home "/address"))))
    (values p (read-file (string-append home "/address")))))

(define (stop-tuna! p address)
  (remote (list (string-append "--to=" address) "(exit)"))
  (test-runner:wait-until (lambda () (processes:status p))))

;; Another user's program: the user namespace maps one of the user's
;; subordinate ids, so the kernel sees a different user. unshare is
;; Linux's, so elsewhere these tests are skipped.
(define (another-user?) (and (processes:program-path "unshare") #t))

(define (%as-another-user program arguments)
  (let ([unshare (processes:program-path "unshare")] [found (processes:program-path program)])
    (unless (and unshare found)
      (errorf 'server-test "these tests need unshare and ~a on the PATH" program))
    (append (list unshare "--user" "--map-users=100000,1,1" "--map-groups=100000,1,1" "--setuid=1" "--setgid=1" found)
            arguments)))

(define (run-as-another-user input program . arguments)
  (let ([command (%as-another-user program arguments)])
    (let-values ([(status output errors)
                  (processes:run (car command) (cdr command) input (processes:options [separate-stderr #t]))])
      (values status (utf8->string output) (utf8->string errors)))))

(define (start-as-another-user program . arguments)
  (let ([command (%as-another-user program arguments)])
    (processes:start (car command) (cdr command) (lambda (bytes end) (void)))))

(on-exit (lambda () (when (file-directory? %short-folder) (%remove-tree %short-folder))))

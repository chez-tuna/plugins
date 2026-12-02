(import (tuna) (test) (test-runner) (processes) (server-test))

(server-test:use-own-runtime-folder!)

(import (server))

(test-runner:wait-until (lambda () (server:address)))

(define (home-of name) (string-append (getenv "HOME") "/" name))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n) (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

(define asked-by-a-child
  "(import (processes))
   (let-values ([(status output errors) (processes:run (car (command-line)) '(\"--remote\" \"(getenv \\\"HOME\\\")\") \"\")])
     (utf8->string output))")

(test "two Tunas side by side: each one's children reach it, and --list shows both"
  (let ([home (home-of "beside")])
    (let-values ([(p address) (server-test:start-tuna! home "server/listening.ss")])
      (check (not (equal? address (server:address))))
      (let-values ([(status output errors) (server-test:remote (list asked-by-a-child))])
        (check-equal? (format "~s\n" (format "~s\n" (getenv "HOME"))) output))
      (let-values ([(status output errors) (server-test:remote (list (string-append "--to=" address) asked-by-a-child))])
        (check-equal? (format "~s\n" (format "~s\n" home)) output))
      (let-values ([(status output errors) (server-test:remote '("--list"))])
        (check (contains? output (format "\n~a\t" (get-process-id))))
        (check (contains? output (format "\n~a\t" (processes:pid p))))
        (check (contains? output (format "\t~a\n" address)))
        (check (contains? output (format "\t~a\n" (server:address)))))
      (server-test:stop-tuna! p address))))

(test "a Tuna started by another's program does not keep the other's TUNA_SOCKET, so its own programs cannot reach the other"
  (check (string? (getenv "TUNA_SOCKET")))
  (let ([home (home-of "nested")])
    (test-runner:make-home! home "server/plain.ss")
    (let-values ([(status output errors)
                  (processes:run (server-test:tuna) '() ""
                    (processes:options [directory home] [environment (test-runner:home-environment home)]))])
      (check-equal? #f (server-test:read-file (string-append home "/inherited"))))))

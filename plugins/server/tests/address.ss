(import (tuna) (test) (test-runner) (processes) (options) (unix-socket) (server-test) (server client)
        (only (host) host-path-owner-and-mode))

(server-test:use-own-runtime-folder!)

(import (server))

(test-runner:wait-until (lambda () (server:address)))

(define (hex64 n)
  (let ([s (number->string n 16)])
    (string-append (make-string (- 16 (string-length s)) #\0) (string-downcase s))))

(define (fnv-1a text)
  (hex64
    (fold-left (lambda (hash byte) (bitwise-and (* (bitwise-xor hash byte) #x100000001b3) #xffffffffffffffff))
               #xcbf29ce484222325 (bytevector->u8-list (string->utf8 text)))))

(define (owner-and-mode path)
  (let ([owner-and-mode (host-path-owner-and-mode path)])
    (format "~a ~o\n" (car owner-and-mode) (logand (cdr owner-and-mode) #o777))))

(define (my-uid)
  (let-values ([(status output errors) (processes:run "id" '("-u"))])
    (utf8->string output)))

(define (home-of name) (string-append (getenv "HOME") "/" name))

(test "the server listens at a socket named by the instance, a hash of Tuna's data folder, in XDG_RUNTIME_DIR/tuna/server, and puts it in TUNA_SOCKET"
  (let ([address (server:address)])
    (check-equal? (string-append (getenv "XDG_RUNTIME_DIR") "/tuna/server") (path-parent address))
    (check-equal? (server/client:socket-folder) (path-parent address))
    (check-equal? (fnv-1a (string-append (getenv "HOME") "/.local/share/tuna")) (path-last address))
    (check-equal? address (getenv "TUNA_SOCKET"))))

(test "the socket is mode 600 and its folder mode 700, both the user's"
  (let ([address (server:address)] [uid (let ([s (my-uid)]) (substring s 0 (- (string-length s) 1)))])
    (check-equal? (format "~a 600\n" uid) (owner-and-mode address))
    (check-equal? (format "~a 700\n" uid) (owner-and-mode (path-parent address)))))

(test "a folder others may open is refused, with a report, and nothing listens there"
  (let ([folder (string-append (server-test:short-folder) "/open")])
    (mkdir folder #o755)
    (chmod folder #o755)
    (check-equal? (list (string-append "not listening at " folder "/socket: the folder " folder " is not safe: its mode is 755, not 700"))
      (map (lambda (c) (apply format (condition-message c) (condition-irritants c)))
           (test-runner:reports-during (lambda () (options:set! server:socket-file (string-append folder "/socket"))))))
    (check-equal? #f (server:address))
    (check (not (file-exists? (string-append folder "/socket"))))
    (options:set! server:socket-file #f)
    (check-equal? (server/client:socket-folder) (path-parent (server:address)))))

(test "server:socket-file moves the server to another path, and TUNA_SOCKET with it"
  (let ([old (server:address)] [new (string-append (server-test:short-folder) "/own/socket")])
    (options:set! server:socket-file new)
    (check-equal? new (server:address))
    (check-equal? new (getenv "TUNA_SOCKET"))
    (check (not (file-exists? old)))
    (check-equal? (format "~a 700\n" (let ([s (my-uid)]) (substring s 0 (- (string-length s) 1)))) (owner-and-mode (path-parent new)))
    (let-values ([(status output errors) (server-test:remote '("(+ 1 2)"))])
      (check-equal? "3\n" output))
    (options:set! server:socket-file #f)
    (check-equal? old (server:address))
    (check (not (file-exists? new)))))

(test "without XDG_RUNTIME_DIR the socket goes in TUNA_TMPDIR/tuna-UID/tuna/server, as tmux's goes in TMUX_TMPDIR"
  (let ([home (home-of "no-runtime")] [tmpdir (string-append (server-test:short-folder) "/no-runtime")])
    (test-runner:make-home! home "server/listening.ss")
    (mkdir tmpdir)
    (let ([p (processes:start (server-test:tuna) '() (lambda (bytes end) (void)) (lambda (status) (void))
               (processes:options [directory home]
                 [environment (cons* '("XDG_RUNTIME_DIR" . #f) (cons "TUNA_TMPDIR" tmpdir)
                                     (test-runner:home-environment home))]))])
      (test-runner:wait-until (lambda () (file-exists? (string-append home "/address"))))
      (let ([address (server-test:read-file (string-append home "/address"))]
            [uid (let ([s (my-uid)]) (substring s 0 (- (string-length s) 1)))])
        (check-equal? (format "~a/tuna-~a/tuna/server/~a" tmpdir uid (fnv-1a (string-append home "/.local/share/tuna")))
          address)
        (server-test:stop-tuna! p address)))))

(define taken-root-test "without XDG_RUNTIME_DIR, a TUNA_TMPDIR/tuna-UID another user made first is refused, though the folders the server makes inside it are the user's")

(if (server-test:another-user?)
    (test taken-root-test
      (let* ([home (home-of "taken-root")] [uid (let ([s (my-uid)]) (substring s 0 (- (string-length s) 1)))]
             [root (format "~a/tmp/tuna-~a" home uid)])
        (test-runner:make-home! home "server/listening.ss")
        (chmod (string-append home "/tmp") #o777)
        (server-test:run-as-another-user "" "mkdir" "-m" "777" root)
        (let ([p (processes:start (server-test:tuna) '() (lambda (bytes end) (void)) (lambda (status) (void))
                   (processes:options [directory home] [separate-stderr #t]
                     [environment (cons* '("XDG_RUNTIME_DIR" . #f) (cons "TUNA_TMPDIR" (string-append home "/tmp"))
                                         (test-runner:home-environment home))]))])
          (test-runner:wait-until (lambda () (file-exists? (string-append home "/address"))))
          (check-equal? #f (server-test:read-file (string-append home "/address")))
          (test-runner:wait-until (lambda () (let ([e (processes:error-output p)]) (and e (> (bytevector-length e) 0)))))
          (check-equal?
            (format "! (server) server: not listening at ~a/tuna/server/~a: the folder ~a is not safe: it belongs to user 100000\n"
              root (fnv-1a (string-append home "/.local/share/tuna")) root)
            (utf8->string (processes:error-output p)))
          (processes:stop! p))))
    (test-runner:skip-test taken-root-test "acting as another user needs unshare"))

(test "(restart) keeps the process and its address; the client says the connection ended, and --wait reaches the Tuna again"
  (let ([home (home-of "restarting")])
    (let-values ([(p address) (server-test:start-tuna! home "server/listening.ss")])
      (let ([pid (processes:pid p)])
        (let-values ([(status output errors) (server-test:remote (list (string-append "--to=" address) "(import (tuna))" "(restart)"))])
          (check-equal? 2 status)
          (check-equal? "tuna: the connection to Tuna ended before its answer\n" errors))
        (let-values ([(status output errors) (server-test:remote (list "--wait" (format "--to=~a" pid) "(list (get-process-id) 'back)"))])
          (check-equal? 0 status)
          (check-equal? (format "(~a back)\n" pid) output))
        (check-equal? address (server-test:read-file (string-append home "/address")))
        (check (not (processes:status p)))
        (server-test:stop-tuna! p address)
        (check (not (file-exists? address)))))))

(test "--wait with a process id waits while that Tuna starts, and reaches it once it listens"
  (let ([home (home-of "starting")])
    (test-runner:make-home! home "server/listening.ss")
    (let* ([p (processes:start (server-test:tuna) '() (lambda (bytes end) (void)) (lambda (status) (void))
                (processes:options [directory home] [environment (test-runner:home-environment home)]))]
           [pid (begin (test-runner:wait-until (lambda () (processes:pid p))) (processes:pid p))])
      (let-values ([(status output errors) (server-test:remote (list "--wait" (format "--to=~a" pid) "(list (get-process-id) 'up)"))])
        (check-equal? 0 status)
        (check-equal? (format "(~a up)\n" pid) output))
      (test-runner:wait-until (lambda () (file-exists? (string-append home "/address"))))
      (server-test:stop-tuna! p (server-test:read-file (string-append home "/address"))))))

(test "a second Tuna of the same data folder finds the address taken, says so and does not listen; the first goes on"
  (let ([home (home-of "first")] [second (home-of "second")])
    (let-values ([(p address) (server-test:start-tuna! home "server/listening.ss")])
      (test-runner:make-home! second "server/listening.ss")
      (let ([q (processes:start (server-test:tuna) '() (lambda (bytes end) (void)) (lambda (status) (void))
                 (processes:options [directory second] [separate-stderr #t]
                   [environment (cons (cons "XDG_DATA_HOME" (string-append home "/.local/share"))
                                      (test-runner:home-environment second))]))])
        (test-runner:wait-until (lambda () (file-exists? (string-append second "/address"))))
        (check-equal? #f (server-test:read-file (string-append second "/address")))
        (test-runner:wait-until (lambda () (let ([e (processes:error-output q)]) (and e (> (bytevector-length e) 0)))))
        (check-equal? (string-append "! (server) server: not listening at " address ": another Tuna listens there\n")
          (utf8->string (processes:error-output q)))
        (processes:stop! q))
      (let-values ([(status output errors) (server-test:remote (list (string-append "--to=" address) "(getenv \"HOME\")"))])
        (check-equal? (format "~s\n" home) output))
      (server-test:stop-tuna! p address))))

(test "a socket file no Tuna answers on, left by one that died, is replaced"
  (let* ([home (home-of "stale")]
         [address (string-append (server/client:socket-folder) "/" (fnv-1a (string-append home "/.local/share/tuna")))])
    (unix-socket-close! (unix-listen address))
    (check (file-exists? address))
    (let-values ([(p listening) (server-test:start-tuna! home "server/listening.ss")])
      (check-equal? address listening)
      (let-values ([(status output errors) (server-test:remote (list (string-append "--to=" address) "'answered"))])
        (check-equal? "answered\n" output))
      (server-test:stop-tuna! p address))))

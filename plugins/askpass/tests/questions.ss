(import (tuna) (test) (test-user) (test-runner) (hooks) (options) (buffers) (views) (layout) (processes) (ask) (minibuffer)
        (program-requests) (askpass) (git) (git-mode) (git-status) (with-editor) (git-commit) (git-status-test)
        (git-test repositories))

(define repo (git-status-test:fresh! "repo"))

(define path git-test/repositories:path)

(define write-file! git-test/repositories:write-file!)

;; Questions are answered by the test as a user would: each reader notes
;; the question and gives the next answer queued for its kind.
(define asked '())

(define answers '())

(define (answer! . given) (set! answers (append answers given)))

(define (take-asked!) (let ([a (reverse asked)]) (set! asked '()) a))

(define said '())

(define (take-said!) (let ([s (reverse said)]) (set! said '()) s))

(define (next-answer kind question)
  (set! asked (cons (list kind question) asked))
  (when (null? answers)
    (error 'askpass-test "no answer" question))
  (let ([a (car answers)])
    (set! answers (cdr answers))
    (if (eq? a 'quit) (raise (make-cancelled #f)) a)))

(define (use-test-readers!)
  (options:set! ask:line-reader (lambda (question default) (next-answer (list 'line default) question))
                ask:password-reader (lambda (question) (next-answer 'password question))
                ask:y-or-n-reader (lambda (question) (next-answer 'y-or-n question))
                ask:yes-or-no-reader (lambda (question) (next-answer 'yes-or-no question))
                ask:message-writer (lambda (text) (set! said (cons text said)))))

(use-test-readers!)

;; A program's requests go in XDG_RUNTIME_DIR, which every test shares,
;; so the commands a test starts get the test's own folder there.
(options:set! git:environment (append (git:environment) (list (cons "XDG_RUNTIME_DIR" (getenv "TMPDIR")))))

(define (ended command)
  (test-runner:wait-until (lambda () (git:command-exit command)))
  (git:command-exit command))

(define (alias! name command) (git-test/repositories:git! "repo" "config" (string-append "alias." name) (string-append "!" command)))

(define (key! name passphrase)
  (git-test/repositories:run! "" "ssh-keygen" "-q" "-t" "ed25519" "-N" passphrase "-f" (path name))
  (path name))

(define key (key! "key" "s3cret"))

(define (public-key) (call-with-input-file (string-append key ".pub") get-line))

(define (key-of public) (substring public 0 (- (string-length public) (string-length (last-word public)) 1)))

(define (last-word s) (let loop ([i (- (string-length s) 1)]) (if (char=? (string-ref s i) #\space) (substring s (+ i 1) (string-length s)) (loop (- i 1)))))

(define (request-folders)
  (filter (lambda (name) (and (>= (string-length name) 13) (string=? "tuna-request." (substring name 0 13))))
          (directory-list (getenv "TMPDIR"))))

(test "askpass:environment names the ask launcher bare for git and ssh, and makes ssh use it"
  (let ([launcher (path ".cache/tuna/request-ask")])
    (check-equal? (list (cons "GIT_ASKPASS" launcher) (cons "SSH_ASKPASS" launcher) (cons "SSH_ASKPASS_REQUIRE" "force"))
                  (askpass:environment))
    (check (file-exists? launcher))))

(test "git asks for a username, the login name its default, then a password; the answers reach it, and the log shows each question, never an answer"
  (alias! "fill" (string-append "printf 'protocol=https\\nhost=example.com\\n\\n' | git -c credential.helper= credential fill > " (path "filled")))
  (answer! "alice" "s3cret")
  (let ([command (git-mode:start repo '("fill") (lambda (c) (void)))])
    (check-equal? 0 (ended command))
    (check-equal? (list (list (list 'line (getenv "USER")) "Username for 'https://example.com': ")
                        (list 'password "Password for 'https://alice@example.com': "))
                  (take-asked!))
    (check-equal? "protocol=https\nhost=example.com\nusername=alice\npassword=s3cret\n"
                  (call-with-input-file (path "filled") get-string-all))
    (check-equal? "Username for 'https://example.com': \nPassword for 'https://alice@example.com': \n" (git:command-output command))
    (check-equal? '() (request-folders))))

;; Some OpenSSH releases, as macOS's, name the key in the question.
(define (passphrase-question? question)
  (let ([start "Enter passphrase"] [end ": "])
    (and (>= (string-length question) (+ (string-length start) (string-length end)))
         (string=? start (substring question 0 (string-length start)))
         (string=? end (substring question (- (string-length question) (string-length end)) (string-length question))))))

(test "ssh asks for a key's passphrase, hidden, through a command git-mode starts"
  (alias! "pub" (string-append "ssh-keygen -y -f " key))
  (answer! "s3cret")
  (let ([command (git-mode:start repo '("pub") (lambda (c) (void)))])
    (check-equal? 0 (ended command))
    (let ([asked (take-asked!)])
      (check-equal? '(password) (map car asked))
      (check (passphrase-question? (cadar asked)))
      (let ([output (git:command-output command)] [shown (string-append (cadar asked) "\n" (key-of (public-key)))])
        (check-equal? shown (substring output 0 (min (string-length shown) (string-length output))))))))

;; The ask launcher run as ssh runs it, with SSH_ASKPASS_PROMPT set, through
;; one wrapper on both of its streams.
(define (ask! question prompt)
  (let* ([requests (program-requests:output-wrapper)] [status (box #f)] [output (box "")]
         [keep (lambda (bytes end) (unless (eof-object? bytes) (set-box! output (string-append (unbox output) (utf8->string bytes)))))]
         [process (processes:start (path ".cache/tuna/request-ask") (list question) (requests keep) (lambda (s) (set-box! status s))
                    (processes:options [environment (append (if prompt (list (cons "SSH_ASKPASS_PROMPT" prompt)) '())
                                                            (program-requests:environment)
                                                            (list (cons "XDG_RUNTIME_DIR" (getenv "TMPDIR"))))])
                    (requests (lambda (bytes end) (void))))])
    (values process status output)))

(define (ended-with status)
  (test-runner:wait-until (lambda () (unbox status)))
  (unbox status))

(test "an unknown host's question is asked yes or no with ssh's text up to (yes/no, and the answer is yes or no"
  (answer! #t)
  (let-values ([(process status output) (ask! "The authenticity of host 'h (::1)' can't be established.\nAre you sure you want to continue connecting (yes/no/[fingerprint])? " #f)])
    (check-equal? 0 (ended-with status))
    (check-equal? "yes\n" (unbox output))
    (check-equal? '((yes-or-no "The authenticity of host 'h (::1)' can't be established.\nAre you sure you want to continue connecting "))
                  (take-asked!))))

(test "ssh's confirm question is asked y or n: y answers yes, n refuses"
  (answer! #t #f)
  (let-values ([(process status output) (ask! "Allow shared connection to h?" "confirm")])
    (check-equal? '(0 "yes\n") (list (ended-with status) (unbox output))))
  (let-values ([(process status output) (ask! "Allow shared connection to h?" "confirm")])
    (check-equal? 1 (ended-with status)))
  (check-equal? '((y-or-n "Allow shared connection to h? ") (y-or-n "Allow shared connection to h? ")) (take-asked!)))

(test "ssh's notice asks nothing: the echo area shows it, and when ssh ends the program the request closes"
  (take-said!)
  (let-values ([(process status output) (ask! "Confirm user presence for key ED25519-SK SHA256:x" "none")])
    (test-runner:wait-until (lambda () (pair? said)))
    (check-equal? '("Confirm user presence for key ED25519-SK SHA256:x") (take-said!))
    (processes:signal! process (processes:signal term))
    (check-equal? 1 (ended-with status))
    (check-equal? '() (request-folders))))

(test "any other question is a secret: password-finders, given its parts, answer before the user is"
  (let* ([targets '()]
         [finder (lambda (target)
                   (set! targets (cons (list (askpass:target-url target) (askpass:target-host target) (askpass:target-user target)
                                             (askpass:target-key-file target) (askpass:target-question target))
                                       targets))
                   (and (equal? (askpass:target-host target) "example.com") "found"))])
    (hooks:add! askpass:password-finders finder)
    (for-each
      (lambda (question answer)
        (let-values ([(process status output) (ask! question #f)])
          (check-equal? 0 (ended-with status))
          (check-equal? (string-append answer "\n") (unbox output))))
      (list "Password for 'https://ada@example.com:8443/x.git': " "ada@example.com's password: " "Enter passphrase for key '/home/ada/.ssh/id_ed25519': "
            "PIN for token: ")
      (begin (answer! "typed" "typed") '("found" "found" "typed" "typed")))
    (hooks:remove! askpass:password-finders finder)
    (check-equal? '(("https://example.com:8443/x.git" "example.com" "ada" #f "Password for 'https://ada@example.com:8443/x.git': ")
                    (#f "example.com" "ada" #f "ada@example.com's password: ")
                    (#f #f #f "/home/ada/.ssh/id_ed25519" "Enter passphrase for key '/home/ada/.ssh/id_ed25519': ")
                    (#f #f #f #f "PIN for token: "))
                  (reverse targets))
    (check-equal? '((password "Enter passphrase for key '/home/ada/.ssh/id_ed25519': ") (password "PIN for token: ")) (take-asked!))))

(test "askers answer first, given the question and SSH_ASKPASS_PROMPT"
  (let* ([seen '()] [asker (lambda (question prompt) (set! seen (cons (list question prompt) seen)) (and (equal? prompt "confirm") "yes"))])
    (hooks:add! askpass:askers asker)
    (let-values ([(process status output) (ask! "Allow?" "confirm")])
      (check-equal? '(0 "yes\n") (list (ended-with status) (unbox output))))
    (hooks:remove! askpass:askers asker)
    (check-equal? '(("Allow?" "confirm")) seen)
    (check-equal? '() (take-asked!))))

(test "C-g at a question refuses it: git fails, the command is canceled, so no Git error is said and the error header stays"
  (take-said!)
  (answer! 'quit)
  (let ([command (git-mode:start repo '("pub") (lambda (c) (void)))])
    (check (not (eqv? 0 (ended command))))
    (git-status-test:settle!)
    (check (git:command-canceled? command))
    (check-equal? '() (take-said!))
    (check-equal? #f (git-mode:last-error repo)))
  (answer! 'quit)
  (check-raises git:failed-condition? (git-mode:run repo '("pub")))
  (git-status-test:settle!)
  (check (git:command-canceled? (car (reverse (git:commands repo)))))
  (check-equal? '() (take-said!))
  (take-asked!))

(test "questions of two repositories asked at once are asked one after the other, in the order they came"
  (let* ([other (git-status-test:sample! "other")] [held '()]
         [holding (lambda (question) (set! asked (cons (list 'password question) asked)) (suspend (lambda (resume) (set! held (cons resume held)))))])
    (git-test/repositories:git! "other" "config" "alias.pub" (string-append "!ssh-keygen -y -f " key))
    (options:set! ask:password-reader holding)
    (let ([first (git-mode:start repo '("pub") (lambda (c) (void)))])
      (test-runner:wait-until (lambda () (= 1 (length held))))
      (let ([second (git-mode:start other '("pub") (lambda (c) (void)))])
        (test-runner:wait-until (lambda () (pair? (request-folders))))
        (test-runner:wait-until (lambda () (= 2 (length (request-folders)))))
        (check-equal? 1 (length held))
        ((car held) (lambda () "s3cret"))
        (test-runner:wait-until (lambda () (= 2 (length held))))
        ((car held) (lambda () "s3cret"))
        (check-equal? '(0 0) (list (ended first) (ended second)))))
    (use-test-readers!)
    (check-equal? 2 (length (take-asked!)))))

(test "k in the command log on a command waiting at a question stops it, and the question closes"
  (options:unset! ask:password-reader)
  (let ([status-view (git-status-test:view)] [command (git-mode:start repo '("pub") (lambda (c) (void)))])
    (test-runner:wait-until (lambda () (minibuffer:current-prompt)))
    (layout:select! status-view)
    (options:set! ask:y-or-n-reader (lambda (question) #t))
    (test-user:press! "$ k")
    (check-equal? -1 (ended command))
    (test-runner:wait-until (lambda () (not (minibuffer:current-prompt))))
    ;; The stopped helper's folder goes as the helper ends, after the
    ;; question has closed.
    (test-runner:wait-until (lambda () (null? (request-folders)))))
  (use-test-readers!))

(test "a commit that asks for a passphrase and its message gets both: the question, then the message buffer"
  (write-file! "repo/.git/hooks/pre-commit" (string-append "#!/bin/sh\nssh-keygen -y -f " key " > /dev/null\n"))
  (git-test/repositories:run! "repo" "chmod" "+x" ".git/hooks/pre-commit")
  (answer! "s3cret")
  (let ([command (git-mode:start repo '("commit") (lambda (c) (void)) (with-editor:environment "GIT_EDITOR"))])
    (let ([message (git-status-test:wait-until-shown "COMMIT_EDITMSG")])
      (let ([asked (take-asked!)])
        (check-equal? '(password) (map car asked))
        (check (passphrase-question? (cadar asked))))
      (buffers:replace! message 1 1 "Signed off\n")
      (test-user:press! "C-c C-c")
      (check-equal? 0 (ended command))
      (check-equal? "Signed off\n" (git-status-test:git-out "repo" "log" "-1" "--format=%s"))))
  (delete-file (path "repo/.git/hooks/pre-commit")))

(test "a repository with a credential helper asks Tuna nothing; the cache helper's daemon outlives the command that started it"
  (mkdir (path "cache") #o700)
  (let ([socket (path "cache/socket")])
    (git-test/repositories:git! "repo" "config" "credential.helper" (string-append "cache --socket=" socket))
    (alias! "approve" "printf 'protocol=https\\nhost=example.com\\nusername=alice\\npassword=cached\\n\\n' | git credential approve")
    (check-equal? 0 (ended (git-mode:start repo '("approve") (lambda (c) (void)))))
    (alias! "fill" (string-append "printf 'protocol=https\\nhost=example.com\\n\\n' | git credential fill > " (path "filled")))
    (check-equal? 0 (ended (git-mode:start repo '("fill") (lambda (c) (void)))))
    (check-equal? '() (take-asked!))
    (check-equal? "protocol=https\nhost=example.com\nusername=alice\npassword=cached\n"
                  (call-with-input-file (path "filled") get-string-all))
    (git-test/repositories:git! "repo" "credential-cache" (string-append "--socket=" socket) "exit")))

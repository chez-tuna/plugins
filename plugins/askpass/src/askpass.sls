#!tuna
(import (program-requests) (ask) (hooks))

(hooks:define-hook askers
  "Procedures of a question's text and its SSH_ASKPASS_PROMPT value or #f, each returning the answer, a string, or #f to leave it to the next; asked first.")

(hooks:define-hook password-finders
  "Procedures of an askpass:target, each returning the secret or #f, asked before the user is.")

(define-record-type (%target %make-target target?)
  (sealed #t)
  (fields url host user key-file question))

(define (%target-field who accessor)
  (lambda (target)
    (unless (target? target)
      (assertion-violation who "not an askpass:target" target))
    (accessor target)))

(define (target-url target) ((%target-field 'askpass:target-url %target-url) target))

(define (target-host target) ((%target-field 'askpass:target-host %target-host) target))

(define (target-user target) ((%target-field 'askpass:target-user %target-user) target))

(define (target-key-file target) ((%target-field 'askpass:target-key-file %target-key-file) target))

(define (target-question target) ((%target-field 'askpass:target-question %target-question) target))

(define (%index-of s part from)
  (let loop ([i from])
    (cond
      [(fx> (fx+ i (string-length part)) (string-length s)) #f]
      [(string=? part (substring s i (fx+ i (string-length part)))) i]
      [else (loop (fx+ i 1))])))

(define (%starts-with? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (%quoted-after s prefix)
  (and (%starts-with? s prefix)
       (let ([end (%index-of s "'" (string-length prefix))])
         (and end (substring s (string-length prefix) end)))))

;; git asks "Password for 'https://ada@example.com': ", ssh "Enter
;; passphrase for key '/home/ada/.ssh/id_ed25519': " and
;; "ada@example.com's password: ", so a finder gets their parts, not the
;; wording.
(define (%target-of question)
  (cond
    [(%quoted-after question "Password for '")
     => (lambda (url)
          (let* ([scheme-end (%index-of url "://" 0)]
                 [authority-start (if scheme-end (fx+ scheme-end 3) 0)]
                 [authority-end (or (%index-of url "/" authority-start) (string-length url))]
                 [authority (substring url authority-start authority-end)]
                 [at (%index-of authority "@" 0)]
                 [host-port (if at (substring authority (fx+ at 1) (string-length authority)) authority)]
                 [colon (%index-of host-port ":" 0)])
            (%make-target (string-append (substring url 0 authority-start) host-port (substring url authority-end (string-length url)))
                          (if colon (substring host-port 0 colon) host-port)
                          (and at (substring authority 0 at))
                          #f question)))]
    [(%quoted-after question "Enter passphrase for key '")
     => (lambda (file) (%make-target #f #f #f file question))]
    [(%index-of question "'s password: " 0)
     => (lambda (end)
          (let* ([who (substring question 0 end)] [at (%index-of who "@" 0)])
            (%make-target #f (if at (substring who (fx+ at 1) (string-length who)) who) (and at (substring who 0 at)) #f question)))]
    [else (%make-target #f #f #f #f question)]))

(define %asking #f)

(define %waiting '())

(define (%leave! t)
  (cond
    [(eq? %asking t)
     (if (null? %waiting)
         (set! %asking #f)
         (let ([next (car %waiting)])
           (set! %waiting (cdr %waiting))
           (set! %asking (car next))
           ((cdr next) void)))]
    [else (set! %waiting (remp (lambda (w) (eq? (car w) t)) %waiting))]))

;; A task's pause leaves its continuation, so the turn is given up in a
;; winder only once the task has stopped pausing.
(define (%in-turn thunk)
  (let ([t (current-task)])
    (dynamic-wind
      void
      (lambda ()
        (if %asking
            (suspend (lambda (resume) (set! %waiting (append %waiting (list (cons t resume))))))
            (set! %asking t))
        (thunk))
      (lambda ()
        (unless (memq (task-state t) '(paused woken))
          (%leave! t))))))

(define (%up-to s part)
  (let ([at (%index-of s part 0)]) (if at (substring s 0 at) s)))

(define (%answer question prompt request)
  (define (answer! text) (program-requests:answer! request (string-append text "\n")))
  (cond
    [(exists (lambda (entry) (let ([a (entry question prompt)]) (and (string? a) a))) (hooks:entries askers)) => answer!]
    [(equal? prompt "none") (ask:message question)]
    [(equal? prompt "confirm")
     (if (ask:y-or-n? (string-append question " ")) (answer! "yes") (program-requests:refuse! request))]
    [(%starts-with? question "Username")
     (answer! (ask:line question (getenv "USER")))]
    [(%index-of question "(yes/no" 0)
     (answer! (if (ask:yes-or-no? (%up-to question "(yes/no")) "yes" "no"))]
    [else
     (let ([target (%target-of question)])
       (answer! (or (exists (lambda (entry) (let ([a (entry target)]) (and (string? a) a))) (hooks:entries password-finders))
                    (ask:password question))))]))

;; A quit while asked is the user's refusal; a request closed while
;; asked, by its program's end, cancels the question with nothing to
;; answer. Any other failure refuses the request before it is reported,
;; so the program does not wait for an answer that cannot come.
(define (%serve request)
  (let ([arguments (program-requests:request-arguments request)]
        [prompt (let ([v (program-requests:request-variable request "SSH_ASKPASS_PROMPT")]) (and v (not (string=? v "")) v))])
    (guard (c [(and (cancelled? c) (not (program-requests:closed? request))) (program-requests:cancel! request)]
              [(not (cancelled? c)) (program-requests:refuse! request) (raise c)])
      (%in-turn (lambda () (%answer (if (pair? arguments) (car arguments) "") prompt request))))))

(define %kind
  (program-requests:define-kind "ask" '("SSH_ASKPASS_PROMPT")
    (lambda (request)
      (let ([arguments (program-requests:request-arguments request)])
        (string-append (if (pair? arguments) (car arguments) "") "\n")))
    %serve))

;; git and ssh run their askpass program with exec, not a shell, so the
;; launcher's path is given bare.
(define (environment)
  (let ([launcher (program-requests:launcher %kind)])
    (list (cons "GIT_ASKPASS" launcher) (cons "SSH_ASKPASS" launcher) (cons "SSH_ASKPASS_REQUIRE" "force"))))

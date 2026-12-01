#!tuna
(import (tables))

(define %request-token
  (let ([bytes (call-with-port (open-file-input-port "/dev/urandom") (lambda (p) (get-bytevector-n p 16)))])
    (apply string-append (map (lambda (b) (format "~(~2,'0x~)" b)) (bytevector->u8-list bytes)))))

(define %tuna-pid (get-process-id))

(define-record-type (%request %make-request %request?)
  (sealed #t)
  (fields kind folder directory arguments variables wrapper (mutable closed?) (mutable task)))

(define %canceled-wrappers (make-weak-eq-hashtable))

(define %open-requests (make-eq-hashtable))

(define-record-type (%kind %make-kind kind?)
  (sealed #t)
  (fields name variables output-text serve owner launcher))

(tables:define-table %kinds "Each kind of request by its name.")

(module %internals
  (helper-path helper-script write-executable! shell-quoted filtering write-answer! read-request)

  (define (cache-folder) (string-append (getenv "HOME") "/.cache/tuna"))

  (define (helper-path) (string-append (cache-folder) "/request"))

  ;; SIGPIPE is ignored and the folder taken out before the end is written:
  ;; when Tuna's end of the pipe is closed, as when Tuna is gone or the
  ;; program is stopped, a write, the shell's own report of a killed sleep
  ;; among them, would raise it and end the shell before it cleans up. An answer
  ;; is a file renamed into place, so the helper never reads half of one,
  ;; and neither standard input nor a signal carries it: git starts its
  ;; askpass program with standard input closed.
  (define helper-script
    (string-append
      "#!/bin/sh\n"
      "trap '' PIPE\n"
      "kind=$1; vars=$2; shift 2\n"
      "d=$(mktemp -d \"${XDG_RUNTIME_DIR:-${TMPDIR:-/tmp}}/tuna-request.XXXXXX\") || exit 1\n"
      "end() { rm -rf \"$d\"; printf '\\033]7563;tuna-request-end;%s;%s\\007\\n' \"$TUNA_REQUEST_TOKEN\" \"$d\" >&2; exit 1; }\n"
      "trap end HUP INT TERM\n"
      "printf '%s\\n' \"$kind\" > \"$d/kind\"; printf '%s\\n' \"$PWD\" > \"$d/directory\"\n"
      "for v in $vars; do eval \"printf '%s=%s\\n' \\\"\\$v\\\" \\\"\\${$v-}\\\"\"; done > \"$d/variables\"\n"
      "for a; do printf '%s\\0' \"$a\"; done > \"$d/arguments\"\n"
      "printf '\\033]7563;tuna-request;%s;%s\\007\\n' \"$TUNA_REQUEST_TOKEN\" \"$d\" >&2\n"
      "while :; do\n"
      "  if [ -e \"$d/answer\" ]; then\n"
      "    { read -r status; cat; } < \"$d/answer\"; rm -rf \"$d\"; [ \"$status\" = ok ]; exit\n"
      "  fi\n"
      "  kill -0 \"$TUNA_PID\" 2>/dev/null || end\n"
      "  sleep 0.1\n"
      "done\n"))

  (define (make-folders! path)
    (let loop ([i 1])
      (let ([slash (let find ([j i]) (cond [(fx= j (string-length path)) #f] [(char=? (string-ref path j) #\/) j] [else (find (fx+ j 1))]))])
        (when slash
          (let ([folder (substring path 0 slash)])
            (unless (file-directory? folder) (mkdir folder)))
          (loop (fx+ slash 1))))))

  ;; sh reads a script as it runs it, so a script a program runs must
  ;; never see its file rewritten in place; a new file is renamed over it.
  (define (write-executable! path text)
    (let ([temporary (string-append path ".new")])
      (make-folders! path)
      (call-with-port (open-file-output-port temporary (file-options no-fail))
        (lambda (p) (put-bytevector p (string->utf8 text))))
      (chmod temporary #o755)
      (rename-file temporary path)))

  (define (shell-quoted s)
    (let loop ([cs (string->list s)] [acc '(#\')])
      (cond
        [(null? cs) (list->string (reverse (cons #\' acc)))]
        [(char=? (car cs) #\') (loop (cdr cs) (append (reverse (string->list "'\\''")) acc))]
        [else (loop (cdr cs) (cons (car cs) acc))])))

  (define (write-answer! request status text)
    (let ([folder (%request-folder request)])
      (and (file-directory? folder)
           (guard (c [(i/o-error? c) #f])
             (let ([temporary (string-append folder "/answer.tmp")])
               (call-with-port (open-file-output-port temporary (file-options no-fail))
                 (lambda (p) (put-bytevector p (string->utf8 (string-append status "\n" text)))))
               (chmod temporary #o600)
               (rename-file temporary (string-append folder "/answer"))
               #t)))))

  (define (file-bytes path)
    (call-with-port (open-file-input-port path) (lambda (p) (let ([b (get-bytevector-all p)]) (if (eof-object? b) #vu8() b)))))

  (define (split bytes separator)
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(fx= i (bytevector-length bytes))
         (reverse (if (fx= start i) acc (cons (utf8->string (subbytes bytes start i)) acc)))]
        [(fx= (bytevector-u8-ref bytes i) separator) (loop (fx+ i 1) (fx+ i 1) (cons (utf8->string (subbytes bytes start i)) acc))]
        [else (loop (fx+ i 1) start acc)])))

  (define (subbytes bytes start end)
    (let ([out (make-bytevector (fx- end start))])
      (bytevector-copy! bytes start out 0 (fx- end start))
      out))

  (define (variable-pair line)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length line)) (cons line "")]
        [(char=? (string-ref line i) #\=) (cons (substring line 0 i) (substring line (fx+ i 1) (string-length line)))]
        [else (loop (fx+ i 1))])))

  ;; Read as the request is taken out of the output, so the kind's text
  ;; lands where the request was; a folder already gone is no request.
  (define (read-request folder wrapper)
    (guard (c [(i/o-error? c) #f])
      (let ([kind (split (file-bytes (string-append folder "/kind")) 10)]
            [directory (split (file-bytes (string-append folder "/directory")) 10)])
        (%make-request (if (pair? kind) (car kind) "") folder (if (pair? directory) (car directory) "/")
                      (split (file-bytes (string-append folder "/arguments")) 0)
                      (map variable-pair (split (file-bytes (string-append folder "/variables")) 10))
                      wrapper #f #f))))

  (define prefix (string->utf8 "\x1b;]7563;tuna-request"))

  ;; A sequence longer than this is no request of ours.
  (define longest-sequence 4096)

  (define (joined a b)
    (if (fx= (bytevector-length a) 0)
        b
        (let ([out (make-bytevector (fx+ (bytevector-length a) (bytevector-length b)))])
          (bytevector-copy! a 0 out 0 (bytevector-length a))
          (bytevector-copy! b 0 out (bytevector-length a) (bytevector-length b))
          out)))

  (define (index-of bv byte from)
    (let loop ([i from])
      (cond
        [(fx= i (bytevector-length bv)) #f]
        [(fx= (bytevector-u8-ref bv i) byte) i]
        [else (loop (fx+ i 1))])))

  (define (prefix-at data i)
    (let ([n (bytevector-length data)] [m (bytevector-length prefix)])
      (let loop ([k 0])
        (cond
          [(fx= k m) 'whole]
          [(fx= (fx+ i k) n) 'cut]
          [(fx= (bytevector-u8-ref data (fx+ i k)) (bytevector-u8-ref prefix k)) (loop (fx+ k 1))]
          [else 'none]))))

  ;; The payload after the prefix: ";TOKEN;FOLDER" for a request,
  ;; "-end;TOKEN;FOLDER" for an end; anything else, or another Tuna's
  ;; token, is not ours.
  (define (parse payload)
    (let* ([end? (and (fx>= (string-length payload) 4) (string=? (substring payload 0 4) "-end"))]
           [rest (if end? (substring payload 4 (string-length payload)) payload)]
           [n (string-length rest)])
      (and (fx> n 0) (char=? (string-ref rest 0) #\;)
           (let ([semicolon (let find ([k 1]) (cond [(fx= k n) #f] [(char=? (string-ref rest k) #\;) k] [else (find (fx+ k 1))]))])
             (and semicolon (string=? (substring rest 1 semicolon) %request-token)
                  (cons (if end? 'end 'request) (substring rest (fx+ semicolon 1) n)))))))

  (define (filtering receiver on-request on-end on-eof)
    (let ([held #vu8()] [skip-newline? #f])
      (lambda (bytes end)
        (cond
          [(eof-object? bytes)
           (when (fx> (bytevector-length held) 0)
             (let ([h held]) (set! held #vu8()) (receiver h end)))
           (on-eof)
           (receiver bytes end)]
          [else
           (let* ([data (joined held bytes)] [n (bytevector-length data)])
             (set! held #vu8())
             (let-values ([(out done) (open-bytevector-output-port)])
               (let loop ([i (if (and skip-newline? (fx> n 0) (fx= (bytevector-u8-ref data 0) 10)) 1 0)])
                 (set! skip-newline? #f)
                 (let ([escape (index-of data 27 i)])
                   (cond
                     [(not escape) (put-bytevector out data i (fx- n i))]
                     [else
                      (put-bytevector out data i (fx- escape i))
                      (case (prefix-at data escape)
                        [(cut) (set! held (subbytes data escape n))]
                        [(none) (put-u8 out 27) (loop (fx+ escape 1))]
                        [else
                         (let* ([start (fx+ escape (bytevector-length prefix))] [bell (index-of data 7 start)])
                           (cond
                             [(and (not bell) (fx< (fx- n escape) longest-sequence)) (set! held (subbytes data escape n))]
                             [(not bell) (put-u8 out 27) (loop (fx+ escape 1))]
                             [else
                              (let* ([parsed (parse (utf8->string (subbytes data start bell)))]
                                     [what (and parsed (car parsed))] [folder (and parsed (cdr parsed))])
                                  (case what
                                    [(request)
                                     (let ([text (on-request folder)])
                                       (when text (put-bytevector out (string->utf8 text))))]
                                    [(end) (on-end folder)]
                                    [else (put-bytevector out data escape (fx- (fx+ bell 1) escape))])
                                  (cond
                                    [(not what) (loop (fx+ bell 1))]
                                    [(fx= (fx+ bell 1) n) (set! skip-newline? #t)]
                                    [(fx= (bytevector-u8-ref data (fx+ bell 1)) 10) (loop (fx+ bell 2))]
                                    [else (loop (fx+ bell 1))]))]))])])))
               (let ([passed (done)])
                 (when (fx> (bytevector-length passed) 0)
                   (receiver passed end)))))])))))

(import %internals)

(define (request? v) (%request? v))

(define (%check-request who v)
  (unless (%request? v)
    (assertion-violation who "not a request" v)))

(define (launcher kind)
  (unless (kind? kind)
    (assertion-violation 'program-requests:launcher "not a kind of request" kind))
  (%kind-launcher kind))

;; A program such as git runs its editor variable through the shell.
(define (launcher-command kind)
  (unless (kind? kind)
    (assertion-violation 'program-requests:launcher-command "not a kind of request" kind))
  (shell-quoted (%kind-launcher kind)))

(define (define-kind name variables output-text serve)
  (unless (and (string? name) (fx> (string-length name) 0)
               (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\-))) (string->list name)))
    (assertion-violation 'program-requests:define-kind "not a name of letters, digits and -" name))
  (unless (and (list? variables) (for-all string? variables))
    (assertion-violation 'program-requests:define-kind "not a list of strings" variables))
  (unless (procedure? output-text)
    (assertion-violation 'program-requests:define-kind "not a procedure" output-text))
  (unless (procedure? serve)
    (assertion-violation 'program-requests:define-kind "not a procedure" serve))
  (let ([defined (tables:ref %kinds name #f)])
    (when (and defined (not (eq? (%kind-owner defined) (current-owner))))
      (assertion-violation 'program-requests:define-kind "a kind of that name is defined already" name)))
  (let* ([path (string-append (helper-path) "-" name)]
         [kind (%make-kind name variables output-text serve (current-owner) path)])
    (write-executable! path
      (string-append "#!/bin/sh\nexec " (shell-quoted (helper-path)) " " (shell-quoted name) " "
                     (shell-quoted (let loop ([vs variables] [acc ""])
                                     (if (null? vs) acc (loop (cdr vs) (if (string=? acc "") (car vs) (string-append acc " " (car vs)))))))
                     " \"$@\"\n"))
    (tables:set! %kinds name kind)
    kind))

(define (environment)
  (list (cons "TUNA_REQUEST_TOKEN" %request-token) (cons "TUNA_PID" (number->string %tuna-pid))))

(define (request-kind request) (%check-request 'program-requests:request-kind request) (%request-kind request))

(define (request-directory request) (%check-request 'program-requests:request-directory request) (%request-directory request))

(define (request-arguments request) (%check-request 'program-requests:request-arguments request) (%request-arguments request))

(define (request-variable request name)
  (%check-request 'program-requests:request-variable request)
  (unless (string? name)
    (assertion-violation 'program-requests:request-variable "not a string" name))
  (let ([pair (assoc name (%request-variables request))])
    (and pair (cdr pair))))

(define (answer! request text)
  (%check-request 'program-requests:answer! request)
  (unless (string? text)
    (assertion-violation 'program-requests:answer! "not a string" text))
  (write-answer! request "ok" text))

(define (refuse! request)
  (%check-request 'program-requests:refuse! request)
  (write-answer! request "refuse" ""))

(define (cancel! request)
  (%check-request 'program-requests:cancel! request)
  (eq-hashtable-set! %canceled-wrappers (%request-wrapper request) #t)
  (write-answer! request "refuse" ""))

(define (closed? request)
  (%check-request 'program-requests:closed? request)
  (%request-closed? request))

(define (canceled? wrapper)
  (unless (procedure? wrapper)
    (assertion-violation 'program-requests:canceled? "not a procedure" wrapper))
  (eq-hashtable-ref %canceled-wrappers wrapper #f))

(define (%close! request)
  (hashtable-delete! %open-requests request)
  (unless (%request-closed? request)
    (%request-closed?-set! request #t)
    (let ([t (%request-task request)])
      (when (and t (not (eq? (task-state t) 'done)))
        (cancel-task t 'closed)))))

(define (%serve! request)
  (let ([kind (tables:ref %kinds (%request-kind request) #f)])
    (if kind
        (call-as-owner (%kind-owner kind)
          (lambda ()
            (%request-task-set! request (spawn-task (lambda (restore) ((%kind-serve kind) request))))
            ((%kind-output-text kind) request)))
        (begin (write-answer! request "refuse" "") #f))))

(define (%open-through wrapper)
  (filter (lambda (r) (eq? wrapper (%request-wrapper r))) (vector->list (hashtable-keys %open-requests))))

(define (output-wrapper)
  (letrec ([wrapper
            (lambda (receiver)
              (unless (procedure? receiver)
                (assertion-violation 'program-requests:output-wrapper "not a procedure" receiver))
              (filtering receiver
                (lambda (folder)
                  (let ([request (read-request folder wrapper)])
                    (and request
                         (begin
                           (hashtable-set! %open-requests request #t)
                           (%serve! request)))))
                (lambda (folder)
                  (for-each %close! (filter (lambda (r) (string=? folder (%request-folder r))) (%open-through wrapper))))
                (lambda () (for-each %close! (%open-through wrapper)))))])
    wrapper))

;; A stopped program's output is no longer delivered, so neither its
;; helper's end nor the output's end reaches the wrapper; its starter
;; says when it has ended.
(define (program-ended! wrapper)
  (unless (procedure? wrapper)
    (assertion-violation 'program-requests:program-ended! "not a procedure" wrapper))
  (for-each %close! (%open-through wrapper)))

(write-executable! (helper-path) helper-script)

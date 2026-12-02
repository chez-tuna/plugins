(import (tuna) (test) (test-runner) (test-user) (web) (options) (buffers) (runs) (processes) (ask) (voice) (voice-test))

(override-set! voice:%start-recognizer voice-test:start-scripted)

(define home (getenv "HOME"))
(define laptop (test-user:client))
(define phone (test-user:open-client))

(define folder (string-append home "/.cache/tuna/voice/"))
(define stored (string-append folder "nemotron-3.5-asr-streaming-0.6b-q8_0-07a08a3a405d.gguf"))
(define part (string-append stored ".part"))
(define older (string-append folder "nemotron-3.5-asr-streaming-0.6b-q8_0-000000000000.gguf"))
(define question "Download the speech model nemotron (984 MB) from huggingface.co into ~/.cache/tuna/voice/? ")

(define (write-file! path text)
  (call-with-output-file path (lambda (p) (put-string p text)) 'truncate))

(define (read-file path) (call-with-input-file path get-string-all))

(define (delete! path) (when (file-exists? path) (delete-file path)))

(define (sha256 text)
  (let-values ([(status output errors) (processes:run "sha256sum" '() text)])
    (substring (utf8->string output) 0 64)))

;; No test downloads the model: the download's address and hash are
;; replaced by a local file's.
(define source (string-append home "/source.gguf"))
(define fifo (string-append home "/fifo"))
(define source-url #f)
(define source-hash #f)
(define commands '())

(define (serve! path hash) (set! source-url (string-append "file://" path)) (set! source-hash hash))

(advice-add! runs:start
  (lambda (next name command . rest)
    (if (and (equal? name "*voice download*") (list? command) (fx= 7 (length command))
             (not (equal? source-url (list-ref command 4))))
        (begin
          (set! commands (append commands (list command)))
          (apply next name (list (list-ref command 0) (list-ref command 1) (list-ref command 2) (list-ref command 3)
                                 source-url (list-ref command 5) source-hash)
                 rest))
        (apply next name command rest))))

(define asked '())
(define told '())
(define answer #f)
(define waiting '())

(options:set! ask:y-or-n-reader
  (lambda (q)
    (set! asked (append asked (list q)))
    (if (eq? answer 'wait)
        (suspend (lambda (resume) (set! waiting (append waiting (list resume)))))
        answer)))

(options:set! ask:message-writer
  (lambda (text)
    (unless (and (fx>= (string-length text) 16) (string=? "*voice download*" (substring text 0 16)))
      (set! told (append told (list text))))))

(define (take-asked!) (let ([a asked]) (set! asked '()) a))
(define (take-told!) (let ([t told]) (set! told '()) t))
(define (wait-told text) (test-runner:wait-until (lambda () (member text told))))

(define (feed-fifo! text)
  (let-values ([(status output errors) (processes:run "/bin/sh" (list "-c" "printf '%s' \"$1\" > \"$0\"" fifo text))])
    (unless (eqv? status 0) (errorf 'feed-fifo! "~a" (utf8->string errors)))))

(define (listen client) (voice:listen-for-text client (lambda (text) (void)) (lambda (end) (void))))

(test "the default model, missing, is asked about: no answers nothing, and no microphone opens"
  (set! answer #f)
  (check-equal? #f (listen laptop))
  (check-equal? (list question) (take-asked!))
  (check-equal? '() (take-told!))
  (check-equal? #f (buffers:find "*voice download*"))
  (check-equal? '() (voice-test:calls-named laptop "voice-start")))

(test "yes downloads it in *voice download*, from its pinned address to its pinned name; no microphone opens, and dictation does not start once it is there"
  (write-file! source "the model")
  (serve! source (sha256 "the model"))
  (set! answer #t)
  (check-equal? #f (listen laptop))
  (check-equal? (list question) (take-asked!))
  (check-equal? '("Downloading the speech model; see *voice download*") told)
  (check-equal? (list (list "https://huggingface.co/mudler/parakeet-cpp-gguf/resolve/07a08a3a405d20c5434b9a1442f6e6cf571f57ad/nemotron-3.5-asr-streaming-0.6b-q8_0.gguf"
                            stored "ba2f13eccd4a5245be728f77e6149bd6a4fdcdd133ff2e08ac6005bcef7a99f1"))
                (map (lambda (c) (list (list-ref c 4) (list-ref c 5) (list-ref c 6))) commands))
  (check (buffers:buffer? (buffers:find "*voice download*")))
  (wait-told "Downloaded the speech model")
  (check-equal? '("Downloading the speech model; see *voice download*" "Downloaded the speech model") (take-told!))
  (check-equal? "the model" (read-file stored))
  (check (not (file-exists? part)))
  (check-equal? '() (voice-test:calls-named laptop "voice-start"))
  (let ([l (listen laptop)])
    (check (voice:listening? l))
    (check-equal? '() (take-asked!))
    (voice:stop! l)))

(test "with an older pin's file there the question says Update, and the download deletes that file"
  (delete! stored)
  (write-file! older "old model")
  (set! answer #t)
  (listen laptop)
  (check-equal? (list "Update the speech model nemotron (984 MB) from huggingface.co into ~/.cache/tuna/voice/? ") (take-asked!))
  (wait-told "Downloaded the speech model")
  (take-told!)
  (check (file-exists? stored))
  (check (not (file-exists? older))))

(test "while the download runs, a listening tells so and asks nothing"
  (delete! stored)
  (let-values ([(status output errors) (processes:run "mkfifo" (list fifo))]) (check-equal? 0 status))
  (serve! fifo (sha256 "slow model"))
  (set! answer #t)
  (listen laptop)
  (take-asked!)
  (take-told!)
  (check-equal? #f (listen phone))
  (check-equal? '() (take-asked!))
  (check-equal? '("The speech model is still downloading; see *voice download*") (take-told!))
  (feed-fifo! "slow model")
  (wait-told "Downloaded the speech model")
  (take-told!)
  (check-equal? "slow model" (read-file stored)))

(test "when two devices both answer yes, the second answer finds the download going and only tells so"
  (delete! stored)
  (serve! fifo (sha256 "the model"))
  (set! answer 'wait)
  (let ([before (length commands)] [first (spawn-task (lambda (restore) (listen laptop)))]
        [second (spawn-task (lambda (restore) (listen phone)))])
    (test-runner:wait-until (lambda () (fx= (length waiting) 2)))
    (check-equal? (list question question) (take-asked!))
    (let ([resumes waiting])
      (set! waiting '())
      ((car resumes) (lambda () #t))
      (test-runner:wait-until (lambda () (memq 'done (map task-state (list first second)))))
      ((cadr resumes) (lambda () #t))
      (check-equal? '(#f #f) (map test-runner:join (list first second))))
    (feed-fifo! "the model")
    (wait-told "Downloaded the speech model")
    (check-equal? '("Downloading the speech model; see *voice download*"
                    "The speech model is still downloading; see *voice download*"
                    "Downloaded the speech model")
                  (take-told!))
    (check-equal? (fx+ before 1) (length commands))))

(test "a failed download says so, and keeps its .part"
  (delete! stored)
  (write-file! part "the mo")
  (serve! (string-append home "/nothing") (sha256 "the model"))
  (set! answer #t)
  (listen laptop)
  (wait-told "Downloading the speech model failed; see *voice download*")
  (take-told!)
  (check (not (file-exists? stored)))
  (check-equal? "the mo" (read-file part)))

(define (size path)
  (let ([text (and (file-exists? path) (read-file path))])
    (if (string? text) (string-length text) 0)))

(test "a stopped download says it failed, and keeps its .part, which the next download resumes"
  (delete! part)
  (serve! fifo (sha256 "unused"))
  ;; curl writes what it reads in blocks, so the writer sends more than
  ;; one before it stalls.
  (let ([writer (processes:start "/bin/sh" (list "-c" "exec 3>\"$0\"; head -c 300000 /dev/zero | tr '\\0' a >&3; sleep 60" fifo)
                  (lambda (bytes end) (void)))])
    (listen laptop)
    (test-runner:wait-until (lambda () (fx> (size part) 0)))
    (runs:stop (buffers:find "*voice download*"))
    (wait-told "Downloading the speech model failed; see *voice download*")
    (processes:stop! writer))
  (take-told!)
  (let* ([kept (read-file part)] [n (string-length kept)])
    (check (fx> n 0))
    (check (for-all (lambda (c) (char=? c #\a)) (string->list kept)))
    (write-file! source (string-append (make-string n #\X) "del"))
    (serve! source (sha256 (string-append kept "del")))
    (listen laptop)
    (wait-told "Downloaded the speech model")
    (take-told!)
    (check-equal? (string-append kept "del") (read-file stored))))

(test "a .part already whole is resumed to nothing and kept"
  (delete! stored)
  (write-file! part "the model")
  (write-file! source "the model")
  (serve! source (sha256 "the model"))
  (listen laptop)
  (wait-told "Downloaded the speech model")
  (take-told!)
  (check-equal? "the model" (read-file stored)))

(test "a download whose SHA-256 is wrong deletes its .part and says so"
  (delete! stored)
  (serve! source (sha256 "another model"))
  (listen laptop)
  (wait-told "The downloaded speech model has the wrong SHA-256; see *voice download*")
  (take-told!)
  (check (not (file-exists? stored)))
  (check (not (file-exists? part))))

(test "without curl or sha256sum on the PATH nothing is asked, and the user is told which"
  (delete! stored)
  (take-asked!)
  (let ([path (getenv "PATH")] [bin (string-append home "/bin")] [curl (processes:program-path "curl")])
    (mkdir bin)
    (putenv "PATH" bin)
    (check-equal? #f (listen laptop))
    (let-values ([(status output errors) (processes:run "/bin/ln" (list "-s" curl (string-append bin "/curl")))])
      (check-equal? 0 status))
    (check-equal? #f (listen laptop))
    (putenv "PATH" path)
    (check-equal? '() (take-asked!))
    (check-equal? '("Downloading the speech model needs curl, which is not on the PATH"
                    "Downloading the speech model needs sha256sum, which is not on the PATH")
                  (take-told!))))

(import (tuna) (test) (test-runner) (test-user) (options) (tables) (processes) (ask) (downloads) (voice) (voice-test))

(override-set! voice:%start-recognizer voice-test:start-scripted)

(define home (getenv "HOME"))
(define laptop (test-user:client))

(define (write-file! path text)
  (call-with-output-file path (lambda (p) (put-string p text)) 'truncate))

(define (read-file path) (call-with-input-file path get-string-all))

(define (sha256 path)
  (let-values ([(status output errors) (processes:run "sha256sum" (list path))])
    (substring (utf8->string output) 0 64)))

(test "the default model is the pinned nemotron, an artifact of downloads"
  (check-equal? 'voice:default-model voice:default-model)
  (check-equal? voice:default-model (options:default voice:model))
  (check-equal? '("the speech model nemotron" "07a08a3a405d")
    (list (downloads:artifact-title voice:default-model) (downloads:artifact-version voice:default-model))))

;; No test downloads the model: its artifact's address and hash are a
;; local file's.
(define source (string-append home "/source.gguf"))
(write-file! source "the model")

(tables:set! downloads:artifacts voice:default-model
  (downloads:artifact "the speech model nemotron" "07a08a3a405d"
    [any (downloads:file (string-append "file://" source) (sha256 source) 9 "nemotron-3.5-asr-streaming-0.6b-q8_0.gguf")]))

(define stored (string-append home "/.cache/tuna/downloads/voice:default-model/07a08a3a405d/nemotron-3.5-asr-streaming-0.6b-q8_0.gguf"))

(define asked '())
(define told '())
(define answer #f)

(options:set! ask:y-or-n-reader (lambda (q) (set! asked (append asked (list q))) answer))
(options:set! ask:message-writer (lambda (text) (set! told (append told (list text)))))

(define (take-asked!) (let ([a asked]) (set! asked '()) a))
(define (take-told!) (let ([t told]) (set! told '()) t))
(define (wait-told text) (test-runner:wait-until (lambda () (member text told))))

(define (listen client) (voice:listen-for-text client (lambda (text) (void)) (lambda (end) (void))))

(test "the default model missing, listen-for-text returns #f, opens no microphone, and downloads asks; a no is told after voice's prefix"
  (set! answer #f)
  (check-equal? #f (listen laptop))
  (wait-told "Voice input could not start: the speech model nemotron was not downloaded")
  (check-equal? (list (format "Download the speech model nemotron 07a08a3a405d from file://~a (0 MB) into ~~/.cache/tuna/downloads/? " source))
                (take-asked!))
  (check-equal? '("Voice input could not start: the speech model nemotron was not downloaded") (take-told!))
  (check-equal? '() (voice-test:calls-named laptop "voice-start")))

(test "a yes downloads the model into downloads' folder; dictation does not start once it is there, and the next listening uses it"
  (set! answer #t)
  (check-equal? #f (listen laptop))
  (wait-told "Downloaded the speech model nemotron 07a08a3a405d")
  (check-equal? '("Downloading the speech model nemotron 07a08a3a405d…" "Downloaded the speech model nemotron 07a08a3a405d") (take-told!))
  (check-equal? "the model" (read-file stored))
  (check-equal? '() (voice-test:calls-named laptop "voice-start"))
  (take-asked!)
  (let ([l (listen laptop)])
    (check (voice:listening? l))
    (check-equal? '(() ()) (list (take-asked!) (take-told!)))
    (voice:stop! l)))

(test "voice:model may name another artifact, which is downloaded the same way; a refusal of downloads is told after voice's prefix"
  (tables:set! downloads:artifacts 'test:model
    (downloads:artifact "the test model" "1" [any (downloads:file (string-append "file://" source) (sha256 source) 9 "model.gguf")]))
  (options:set! voice:model 'test:model)
  (options:set! downloads:when-missing (downloads:missing never))
  (check-equal? #f (listen laptop))
  (wait-told "Voice input could not start: the test model is not downloaded; downloads:fetch fetches it")
  (take-told!)
  (options:set! downloads:when-missing (downloads:missing always))
  (check-equal? #f (listen laptop))
  (wait-told "Downloaded the test model 1")
  (take-told!)
  (let ([l (listen laptop)])
    (check (voice:listening? l))
    (voice:stop! l))
  (check-equal? '() (take-asked!))
  (options:unset! downloads:when-missing voice:model))

(test "a listening while the model downloads is told that it is still downloading, and opens no microphone"
  (let* ([gate (string-append home "/gate")] [log (string-append home "/curl.log")] [bin (string-append home "/gated-curl")]
         [before (getenv "PATH")])
    (mkdir bin)
    (write-file! (string-append bin "/curl")
      (format "#!/bin/sh\necho start >> '~a'\nwhile [ ! -e '~a' ]; do sleep 0.02; done\nexec '~a' \"$@\"\n"
        log gate (processes:program-path "curl")))
    (chmod (string-append bin "/curl") #o755)
    (putenv "PATH" (string-append bin ":" before))
    (tables:set! downloads:artifacts 'test:slow-model
      (downloads:artifact "the slow test model" "1" [any (downloads:file (string-append "file://" source) (sha256 source) 9 "model.gguf")]))
    (options:set! voice:model 'test:slow-model)
    (set! answer #t)
    (voice-test:forget-page-calls! laptop)
    (check-equal? #f (listen laptop))
    (test-runner:wait-until (lambda () (file-exists? log)))
    (check-equal? #f (listen laptop))
    (wait-told "The slow test model 1 is still downloading")
    (write-file! gate "")
    (wait-told "Downloaded the slow test model 1")
    (putenv "PATH" before)
    (check-equal? '("Downloading the slow test model 1…" "The slow test model 1 is still downloading" "Downloaded the slow test model 1")
                  (take-told!))
    (check-equal? '() (voice-test:calls-named laptop "voice-start"))
    (take-asked!)
    (options:unset! voice:model)))

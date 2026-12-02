#!tuna
(import (web) (jobs) (runs) (processes) (ask) (hooks) (options) (tables))

(define %self (current-owner))

(define %main-thread (get-thread-id))

(define (%check-main-thread who)
  (unless (fx= (get-thread-id) %main-thread)
    (assertion-violation who "not on the main thread")))

(define-record-type (%model %make-model %model?)
  (sealed #t)
  (fields (immutable title %model-title) (immutable name %model-name) (immutable revision %model-revision)
          (immutable bytes %model-bytes) (immutable sha256 %model-sha256) (immutable url %model-url)))

(define %text-model
  (%make-model "nemotron" "nemotron-3.5-asr-streaming-0.6b-q8_0" "07a08a3a405d20c5434b9a1442f6e6cf571f57ad" 983696512
    "ba2f13eccd4a5245be728f77e6149bd6a4fdcdd133ff2e08ac6005bcef7a99f1"
    "https://huggingface.co/mudler/parakeet-cpp-gguf/resolve/07a08a3a405d20c5434b9a1442f6e6cf571f57ad/nemotron-3.5-asr-streaming-0.6b-q8_0.gguf"))

(define %folder "~/.cache/tuna/voice/")

;; The name carries the pinned revision, so a new pin downloads again.
(define (%stored-name m)
  (string-append (%model-name m) "-" (substring (%model-revision m) 0 12) ".gguf"))

(define (%home-relative? path)
  (and (fx>= (string-length path) 2) (char=? (string-ref path 0) #\~) (char=? (string-ref path 1) #\/)))

(define (%expand path)
  (if (%home-relative? path)
      (string-append (or (getenv "HOME") "") (substring path 1 (string-length path)))
      path))

;; Chez counts ~user/ as absolute too, but only ~/ is expanded here.
(options:define-option model (string-append %folder (%stored-name %text-model))
  (lambda (v)
    (and (string? v)
         (or (%home-relative? v)
             (and (path-absolute? v) (not (char=? (string-ref v 0) #\~))))))
  "The speech model file, absolute or starting with ~/. Only the default is downloaded when missing.")

(options:define-option language #f (lambda (v) (or (not v) (and (string? v) (fx> (string-length v) 0))))
  "A language hint for the speech model, such as \"en\", or #f to leave it to the model.")

;; A job's thread runs no changeable definition, so the work is in a
;; plain library.
(jobs:define-worker (%recognizer input emit receive)
  (import (parakeet) (voice transcript))
  (let* ([m (load-model (car input))]
         [s (open-asr-stream m (if (cdr input) (asr-stream-options [language (cdr input)]) (asr-stream-options)))])
    (dynamic-wind
      void
      (lambda ()
        (transcribe receive emit
          (lambda (samples) (let-values ([(text events) (asr-stream-feed s samples)]) text))
          (lambda () (asr-stream-finish s))))
      (lambda ()
        (close-asr-stream s)
        (close-model m)))))

(define (%start-recognizer input on-result on-end)
  (jobs:start %recognizer input on-result on-end))

(define-record-type (%listening %make-listening %listening?)
  (sealed #t)
  (fields (immutable number %listening-number) (immutable client %listening-client)
          (immutable owner %listening-owner) (immutable on-text %listening-on-text)
          (immutable on-end %listening-on-end)
          (mutable job %listening-job %listening-job-set!)
          (mutable ended? %listening-ended? %listening-ended?-set!)))

(define %current #f)

(define %count 0)

;; The upload handler reads the captures on a server thread, so each
;; list put here is never changed afterwards.
(define %captures (box '()))

(define (%publish!)
  (let ([captures (if %current
                      (list (list (%listening-number %current) (%listening-client %current) (%listening-job %current)))
                      '())])
    (memory-order-release)
    (set-box! %captures captures)))

(define (%published)
  (let ([captures (unbox %captures)])
    (memory-order-acquire)
    captures))

(define (%end! l end)
  (unless (%listening-ended? l)
    (%listening-ended?-set! l #t)
    (when (eq? %current l)
      (set! %current #f)
      (%publish!))
    (call-as-owner (%listening-owner l) (lambda () ((%listening-on-end l) end)))))

(define (%result l v)
  (when (and (not (%listening-ended? l)) (pair? v) (eq? (car v) 'text))
    (call-as-owner (%listening-owner l) (lambda () ((%listening-on-text l) (cdr v))))))

(define %run-name "*voice download*")

(define %download #f)

(define (%url-host url)
  (let* ([start (let ([i (let loop ([i 0]) (cond [(fx>= (fx+ i 2) (string-length url)) #f]
                                                   [(string=? "://" (substring url i (fx+ i 3))) i]
                                                   [else (loop (fx+ i 1))]))])
                  (if i (fx+ i 3) 0))]
         [end (let loop ([i start]) (if (or (fx= i (string-length url)) (char=? (string-ref url i) #\/)) i (loop (fx+ i 1))))])
    (substring url start end)))

(define (%older-files m)
  (let* ([folder (%expand %folder)] [prefix (string-append (%model-name m) "-")] [current (%stored-name m)]
         [size (fx+ (string-length prefix) 12 5)])
    (if (file-directory? folder)
        (map (lambda (name) (string-append folder name))
             (filter (lambda (name)
                       (and (fx= (string-length name) size)
                            (not (string=? name current))
                            (string=? prefix (substring name 0 (string-length prefix)))
                            (string=? ".gguf" (substring name (fx- size 5) size))))
                     (directory-list folder)))
        '())))

(define (%question m)
  (format "~a the speech model ~a (~a MB) from ~a into ~a? " (if (null? (%older-files m)) "Download" "Update")
    (%model-title m) (exact (round (/ (%model-bytes m) 1000000))) (%url-host (%model-url m)) %folder))

;; Positional parameters carry the address and paths, so nothing in them
;; is read by the shell. A complete .part resumed gets HTTP 416, which
;; curl takes as already downloaded. A resumed download keeps what it
;; had, so one whose hash is wrong must go, or every resume would keep it.
(define %download-script
  "set -ex
mkdir -p \"$(dirname \"$2\")\"
curl --fail --location --continue-at - --output \"$2.part\" \"$1\"
if ! echo \"$3  $2.part\" | sha256sum --check --status; then rm -f \"$2.part\"; exit 3; fi
mv \"$2.part\" \"$2\"")

(define (%cannot-download)
  (cond
    [%download (format "The speech model is still downloading; see ~a" %run-name)]
    [(not (processes:program-path "curl")) "Downloading the speech model needs curl, which is not on the PATH"]
    [(not (processes:program-path "sha256sum")) "Downloading the speech model needs sha256sum, which is not on the PATH"]
    [else #f]))

(define (%start-download! m file)
  (let ([b (call-as-owner %self
             (lambda ()
               (runs:start %run-name
                 (list "/bin/sh" "-c" %download-script "voice-download" (%model-url m) file (%model-sha256 m)))))])
    (set! %download b)
    (ask:message (format "Downloading the speech model; see ~a" %run-name))))

(define (%download-ended buffer end)
  (when (eq? buffer %download)
    (set! %download #f)
    (cond
      [(eqv? end 0)
       (for-each delete-file (%older-files %text-model))
       (ask:message "Downloaded the speech model")]
      [(eqv? end 3) (ask:message (format "The downloaded speech model has the wrong SHA-256; see ~a" %run-name))]
      [else (ask:message (format "Downloading the speech model failed; see ~a" %run-name))])))

(define (%model-file who)
  (let ([file (%expand (model))])
    (cond
      [(file-exists? file) file]
      [(not (string=? (model) (options:default model))) (error who (format "No speech model at ~a" (model)))]
      [(%cannot-download) => (lambda (text) (ask:message text) #f)]
      [(ask:y-or-n? (%question %text-model))
       (cond
         [(file-exists? file) #f]
         [(%cannot-download) => (lambda (text) (ask:message text) #f)]
         [else (%start-download! %text-model file) #f])]
      [else #f])))

(define (%check-listening who l)
  (unless (%listening? l)
    (assertion-violation who "not a listening" l)))

(define (stop! l)
  (%check-main-thread 'voice:stop!)
  (%check-listening 'voice:stop! l)
  (unless (%listening-ended? l)
    (jobs:stop! (%listening-job l))
    (web:call-page! (%listening-client l) "voice-stop" (%listening-number l))
    (%end! l 'stopped)))

(define (close-input! l)
  (%check-main-thread 'voice:close-input!)
  (%check-listening 'voice:close-input! l)
  (unless (%listening-ended? l)
    (web:call-page! (%listening-client l) "voice-stop" (%listening-number l))))

(define (listening? v) (and (%listening? v) (not (%listening-ended? v))))

(define (listening-client l)
  (%check-listening 'voice:listening-client l)
  (%listening-client l))

(define (listen-for-text client on-text on-end)
  (%check-main-thread 'voice:listen-for-text)
  (unless (web:client? client)
    (assertion-violation 'voice:listen-for-text "not a client" client))
  (unless (procedure? on-text)
    (assertion-violation 'voice:listen-for-text "not a procedure" on-text))
  (unless (procedure? on-end)
    (assertion-violation 'voice:listen-for-text "not a procedure" on-end))
  (let ([file (%model-file 'voice:listen-for-text)])
    (and file
         (begin
           (when %current (stop! %current))
           (set! %count (fx+ %count 1))
           (let ([l (%make-listening %count client (current-owner) on-text on-end #f #f)])
             (%listening-job-set! l
               (call-as-owner %self
                 (lambda ()
                   (%start-recognizer (cons file (language))
                     (lambda (v) (%result l v))
                     (lambda (end) (unless (eq? end 'stopped) (%end! l end)))))))
             (set! %current l)
             (%publish!)
             (web:call-page! client "voice-start"
               (list (cons "capture" (%listening-number l)) (cons "rate" 16000) (cons "chunk" 1600)))
             l)))))

(define (%upload client bytes)
  (let ([n (bytevector-length bytes)])
    (when (and (fx>= n 4) (fx= 0 (fxand n 3)))
      (let ([capture (assv (bytevector-u32-ref bytes 0 (endianness little)) (%published))])
        (when (and capture (eq? (cadr capture) client))
          (jobs:send! (caddr capture)
            (if (fx= n 4)
                'end
                (let ([samples (make-bytevector (fx- n 4))])
                  (bytevector-copy! bytes 4 samples 0 (fx- n 4))
                  (cons 'audio samples)))))))))

(define (%field item key) (cdr (or (assoc key item) '(#f . #f))))

(define (%problem-text problem name)
  (cond
    [(equal? problem "insecure") "The browser gives the microphone only to HTTPS and localhost pages"]
    [(equal? problem "unavailable") "This browser cannot capture audio here (no getUserMedia or AudioWorklet)"]
    [(equal? problem "denied") "The browser was not allowed to use the microphone"]
    [(equal? problem "no-microphone") "No microphone was found"]
    [(equal? problem "ended") "The microphone stopped"]
    [(and (string? name) (fx<= 1 (string-length name) 64) (for-all char-alphabetic? (string->list name)))
     (format "The microphone failed (~a)" name)]
    [else "The microphone failed"]))

(define (%problem client item)
  (let ([l %current])
    (when (and l (eq? (%listening-client l) client) (eqv? (%field item "capture") (%listening-number l)))
      (jobs:stop! (%listening-job l))
      (%end! l (condition (make-error) (make-who-condition 'voice)
                 (make-message-condition (%problem-text (%field item "problem") (%field item "name"))))))))

(define (%client-removed client)
  (when (and %current (eq? (%listening-client %current) client))
    (stop! %current)))

(tables:set! web:scripts 'voice "voice/voice.js")
(tables:set! web:upload-handlers "voice" %upload)
(tables:set! web:input-handlers "voice-problem" %problem)
(hooks:add! web:client-removed %client-removed)
(hooks:add! runs:ended %download-ended)

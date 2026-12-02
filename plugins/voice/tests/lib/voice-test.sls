#!tuna
(import (web) (jobs) (tables) (options) (test-runner) (test-user) (voice))

;; Stands in for the speech model: a chunk's samples are a piece of text,
;; padded with NULs, which the recogniser decides on at once; text after a
;; | in it waits until the audio ends, as words the model has not decided
;; on yet do. The language tags and the cleaning are voice's own.
(jobs:define-worker (scripted input emit receive)
  (import (voice transcript))
  (let ([undecided ""])
    (transcribe receive emit
      (lambda (samples)
        (let* ([text (list->string (remv #\nul (string->list (utf8->string samples))))]
               [bar (let loop ([i 0]) (cond [(fx= i (string-length text)) #f]
                                            [(char=? (string-ref text i) #\|) i]
                                            [else (loop (fx+ i 1))]))])
          (if bar
              (begin
                (set! undecided (string-append undecided (substring text (fx+ bar 1) (string-length text))))
                (substring text 0 bar))
              text)))
      (lambda () undecided))))

(jobs:define-worker (failing input emit receive)
  (receive)
  (error 'recogniser "the model could not be read"))

(define (start-scripted input on-result on-end) (jobs:start scripted input on-result on-end))

(define (start-failing input on-result on-end) (jobs:start failing input on-result on-end))

;; voice:model names a file that is not the default, so it is never
;; downloaded; the scripted recogniser reads nothing from it.
(define (use-model-file!)
  (let ([file (string-append (getenv "HOME") "/model.gguf")])
    (unless (file-exists? file)
      (call-with-output-file file (lambda (p) (put-string p "model"))))
    (options:set! voice:model file)
    file))

(define (%page-calls client)
  (test-user:take-page-calls! client))

(define %calls (make-weak-eq-hashtable))

(define (page-calls client)
  (let ([calls (append (hashtable-ref %calls client '()) (%page-calls client))])
    (hashtable-set! %calls client calls)
    calls))

(define (forget-page-calls! client)
  (page-calls client)
  (hashtable-set! %calls client '()))

(define (calls-named client name)
  (map cdr (filter (lambda (call) (equal? name (car call))) (page-calls client))))

(define (%field alist key) (cdr (assoc key alist)))

(define (capture client)
  (let ([starts (calls-named client "voice-start")])
    (and (pair? starts) (%field (car (last-pair starts)) "capture"))))

(define (chunk number text)
  (let* ([bytes (string->utf8 text)]
         [size (fx* 4 (fxquotient (fx+ (bytevector-length bytes) 3) 4))]
         [c (make-bytevector (fx+ 4 size) 0)])
    (bytevector-u32-set! c 0 number (endianness little))
    (bytevector-copy! bytes 0 c 4 (bytevector-length bytes))
    c))

;; What the page uploads; the handler runs here, on the main thread,
;; where the server would run it on one of its own.
(define (upload! client bytes)
  ((tables:ref web:upload-handlers "voice") client bytes))

(define say!
  (case-lambda
    [(client text) (say! client (capture client) text)]
    [(client number text) (upload! client (chunk number text))]))

(define end-audio!
  (case-lambda
    [(client) (end-audio! client (capture client))]
    [(client number) (upload! client (chunk number ""))]))

(define (problem! client problem . name)
  (web:post-input! client
    (append (list (cons "type" "voice-problem") (cons "capture" (capture client)) (cons "problem" problem))
            (if (null? name) '() (list (cons "name" (car name))))))
  (test-user:settle))

;; Stands in for the speech model when a browser's microphone sends real
;; audio: at the end it gives how many samples came and whether any was
;; louder than silence.
(jobs:define-worker (measuring input emit receive)
  (import (voice transcript))
  (let ([count 0] [loud? #f])
    (transcribe receive emit
      (lambda (samples)
        (let ([n (fxquotient (bytevector-length samples) 4)])
          (set! count (+ count n))
          (do ([i 0 (fx+ i 1)]) ((fx= i n))
            (when (> (abs (bytevector-ieee-single-ref samples (fx* i 4) (endianness little))) 0.01)
              (set! loud? #t))))
        "")
      (lambda () (format "~a samples ~a" count (if loud? "loud" "silent"))))))

(define (start-measuring input on-result on-end) (jobs:start measuring input on-result on-end))

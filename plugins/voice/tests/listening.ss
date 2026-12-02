(import (tuna) (test) (test-runner) (test-user) (web) (options) (voice) (voice-test))

(override-set! voice:%start-recognizer voice-test:start-scripted)
(define model-file (voice-test:use-model-file!))

(define laptop (test-user:client))
(define phone (test-user:open-client))

(define heard '())
(define ends '())

(define (listen client)
  (set! heard '())
  (set! ends '())
  (voice:listen-for-text client (lambda (text) (set! heard (append heard (list text)))) (lambda (end) (set! ends (append ends (list end))))))

(define (wait-heard n) (test-runner:wait-until (lambda () (fx>= (length heard) n))))

(define (wait-ended) (test-runner:wait-until (lambda () (pair? ends))))

(test "a listening asks the client's page to capture at 16,000 Hz in chunks of 1,600 samples, numbered"
  (let ([l (listen laptop)])
    (check (voice:listening? l))
    (check (eq? laptop (voice:listening-client l)))
    (let ([start (car (voice-test:calls-named laptop "voice-start"))])
      (check-equal? '(16000 1600) (list (cdr (assoc "rate" start)) (cdr (assoc "chunk" start))))
      (check (fixnum? (cdr (assoc "capture" start)))))
    (voice:stop! l)))

(test "each piece the recogniser decides on reaches on-text in order"
  (let ([l (listen laptop)])
    (voice-test:say! laptop "Dear")
    (voice-test:say! laptop " Sam,")
    (voice-test:say! laptop " new li")
    (voice-test:say! laptop "ne.")
    (wait-heard 4)
    (check-equal? '("Dear" " Sam," " new li" "ne.") heard)
    (voice:stop! l)))

(test "voice never delivers a language tag, nor the space before it, even when a piece ends inside one"
  (let ([l (listen laptop)])
    (voice-test:say! laptop " notes. <en")
    (voice-test:say! laptop "-US>")
    (voice-test:say! laptop " Thanks <en-US> for")
    (voice-test:say! laptop " J. <en-US>")
    (voice-test:end-audio! laptop)
    (wait-ended)
    (check-equal? '(" notes." " Thanks for" " J.") heard)
    (check-equal? '(#f) ends)))

(test "voice:close-input! asks the page to stop; the text the recogniser still held comes, then on-end gets #f"
  (let* ([l (listen laptop)] [number (voice-test:capture laptop)])
    (voice-test:say! laptop " hello| world.")
    (wait-heard 1)
    (voice-test:forget-page-calls! laptop)
    (voice:close-input! l)
    (check-equal? (list number) (voice-test:calls-named laptop "voice-stop"))
    (check (voice:listening? l))
    (voice-test:end-audio! laptop number)
    (wait-ended)
    (check-equal? '(" hello" " world.") heard)
    (check-equal? '(#f) ends)
    (check (not (voice:listening? l)))))

(test "voice:stop! ends at once: on-end gets stopped, the page is told, and later chunks are dropped"
  (let* ([l (listen laptop)] [number (voice-test:capture laptop)])
    (voice-test:forget-page-calls! laptop)
    (voice:stop! l)
    (check-equal? '(stopped) ends)
    (check-equal? (list number) (voice-test:calls-named laptop "voice-stop"))
    (voice-test:say! laptop number " late")
    (voice:stop! l)
    (voice:close-input! l)
    (test-user:settle)
    (check-equal? '() heard)
    (check-equal? '(stopped) ends)))

(test "a listening on another client stops the first; a chunk from a client that is not the capture's is dropped"
  (let* ([first (listen laptop)] [first-ends (lambda () ends)])
    (let ([second (voice:listen-for-text phone (lambda (text) (set! heard (append heard (list text)))) (lambda (end) (void)))])
      (check-equal? '(stopped) (first-ends))
      (check (not (voice:listening? first)))
      (voice-test:say! laptop (voice-test:capture phone) " wrong")
      (voice-test:say! phone " right")
      (wait-heard 1)
      (check-equal? '(" right") heard)
      (voice:stop! second))))

(test "a client that goes away stops its listening"
  (let* ([gone (test-user:open-client)] [l (listen gone)])
    (web:close-client! gone)
    (test-user:settle)
    (check-equal? '(stopped) ends)
    (check (not (voice:listening? l)))))

(test "a problem the page reports ends the listening with a condition carrying its sentence"
  (for-each
    (lambda (problem expected)
      (let ([l (listen laptop)])
        (apply voice-test:problem! laptop problem)
        (check-equal? (list expected) (map condition-message ends))
        (check (not (voice:listening? l)))))
    '(("insecure") ("unavailable") ("denied" "NotAllowedError") ("no-microphone" "NotFoundError") ("ended")
      ("error" "AbortError") ("error"))
    '("The browser gives the microphone only to HTTPS and localhost pages"
      "This browser cannot capture audio here (no getUserMedia or AudioWorklet)"
      "The browser was not allowed to use the microphone"
      "No microphone was found"
      "The microphone stopped"
      "The microphone failed (AbortError)"
      "The microphone failed")))

(test "a problem for an older capture changes nothing"
  (let* ([l (listen laptop)] [old (voice-test:capture laptop)])
    (voice:stop! l)
    (let ([l (listen laptop)])
      (web:post-input! laptop (list (cons "type" "voice-problem") (cons "capture" old) (cons "problem" "ended")))
      (test-user:settle)
      (check (voice:listening? l))
      (voice:stop! l))))

(test "a recogniser that fails ends the listening with its condition, which is reported"
  (override-set! voice:%start-recognizer voice-test:start-failing)
  (let ([reported (test-runner:reports-during (lambda () (listen laptop) (voice-test:say! laptop "x")) 1)])
    (wait-ended)
    (check-equal? '("the model could not be read") (map condition-message reported))
    (check (eq? (car reported) (car ends))))
  (override-set! voice:%start-recognizer voice-test:start-scripted))

(test "voice:model naming a missing file that is not the default raises, and starts nothing"
  (options:set! voice:model "/nowhere/model.gguf")
  (voice-test:forget-page-calls! laptop)
  (check-raises (test-runner:raised-with 'voice:listen-for-text "No speech model at /nowhere/model.gguf")
    (listen laptop))
  (check-equal? '() (voice-test:calls-named laptop "voice-start"))
  (options:set! voice:model model-file))

(test "the procedures check their arguments, and run only on the main thread"
  (check-raises (test-runner:raised-with 'voice:listen-for-text "not a client") (voice:listen-for-text 'laptop void void))
  (check-raises (test-runner:raised-with 'voice:listen-for-text "not a procedure") (voice:listen-for-text laptop 'x void))
  (check-raises (test-runner:raised-with 'voice:stop! "not a listening") (voice:stop! 'l))
  (check-raises (test-runner:raised-with 'voice:close-input! "not a listening") (voice:close-input! 'l))
  (check-equal? #f (voice:listening? 'l))
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (check-raises (test-runner:raised-with 'voice:listen-for-text "not on the main thread")
                        (test-runner:join (fork-task (lambda (restore) (voice:listen-for-text laptop void void))))))
                    1)])
    (check-equal? '("not on the main thread") (map condition-message reported))))

(test "the language hint is #f, or a string"
  (check-equal? #f (voice:language))
  (options:set! voice:language "en")
  (check-equal? "en" (voice:language))
  (check-raises (lambda (c) #t) (options:set! voice:language 'en))
  (options:set! voice:language #f))

(import (tuna) (test) (test-runner) (test-user) (web) (keys) (options) (buffers) (views) (layout) (modes) (echo-area) (minibuffer) (ask) (document) (file-picker) (command-picker)
        (voice) (voice-test) (voice-dictation))

(override-set! voice:%start-recognizer voice-test:start-scripted)
(voice-test:use-model-file!)
(options:set! voice-dictation:silence-stop #f)
(keys:bind! keys:global "C-c v" voice-dictation:dictate)

(define laptop (test-user:client))
(define phone (test-user:open-client))

;; Counts each piece dictation types, through advice, which also shows
;; that dictation calls the changeable procedure.
(define typed 0)
(advice-add! voice-dictation:type (lambda (next client view text) (set! typed (fx+ typed 1)) (next client view text)))

(define (say! client . pieces)
  (let ([goal (fx+ typed (length pieces))])
    (for-each (lambda (piece) (voice-test:say! client piece)) pieces)
    (test-runner:wait-until (lambda () (fx>= typed goal)))
    (test-user:settle)))

(define (dictating?) (and (member "Dictating" (map modes:lighter (modes:active-minor-modes (layout:selected-view)))) #t))

(define (stop-calls client) (voice-test:calls-named client "voice-stop"))

(define (finish-audio! client)
  (let ([number (voice-test:capture client)])
    (test-runner:wait-until (lambda () (member number (stop-calls client))))
    (voice-test:end-audio! client number)
    (test-runner:wait-until (lambda () (not (dictating?))))
    (test-user:settle)))

(define (start! client)
  (voice-test:forget-page-calls! client)
  (test-user:press! client "C-c v")
  (check (dictating?)))

(define (stop! client)
  (when (dictating?)
    (test-user:press! client "C-c v")
    (finish-audio! client)))

(test "C-c v asks the page to capture, says how to stop, and every view's status line shows Dictating"
  (test-user:show! "hello|")
  (test-user:press! "C-x 2")
  (check-equal? #f (dictating?))
  (start! laptop)
  (check-equal? 1 (length (voice-test:calls-named laptop "voice-start")))
  (check-equal? "Dictating… (C-c v to stop)" (echo-area:current-message))
  (check (for-all (lambda (v) (member "Dictating" (map modes:lighter (modes:active-minor-modes v)))) (layout:views)))
  (test-user:press! "C-x 1"))

(test "a piece is typed at point"
  (say! laptop " world.")
  (check-equal? "hello world.|" (test-user:text)))

(test "a leading space is dropped at a line start or after whitespace"
  (test-user:press! "RET")
  (say! laptop " Next")
  (test-user:press! "SPC")
  (say! laptop " one")
  (check-equal? "hello world.\nNext one|" (test-user:text)))

(test "punctuation heard after point moved goes where the last piece ended; the rest is typed at point"
  (test-user:press! "C-a")
  (say! laptop ". And")
  (check-equal? "hello world.\nAnd|Next one." (test-user:text))
  (say! laptop ",")
  (check-equal? "hello world.\nAnd,|Next one." (test-user:text)))

(test "undo takes dictated text back in groups of at most 20 characters, as typed text; a moved mark is a group of its own"
  (test-user:show! "|")
  (test-user:type! (make-string 45 #\a))
  (test-user:press! "C-/")
  (let ([typed-after-undo (test-user:text)])
    (test-user:show! "|")
    (say! laptop " bbbbbbbbbbbbbbb" "bbbbbbbbbbbbbbb" "bbbbbbbbbbbbbbb")
    (test-user:press! "C-/")
    (check-equal? (string-length typed-after-undo) (string-length (test-user:text))))
  (test-user:show! "|")
  (say! laptop "Words")
  (test-user:press! "C-a")
  (say! laptop ". Then")
  (check-equal? "Then|Words." (test-user:text))
  (test-user:press! "C-/")
  (check-equal? "|Words." (test-user:text))
  (test-user:press! "C-/")
  (check-equal? "Words|" (test-user:text)))

(test "what the user types between pieces goes in at point, the next piece after it, and dictation stays on"
  (test-user:show! "one|")
  (say! laptop " two")
  (test-user:type! "x")
  (say! laptop " three")
  (check-equal? "one twox three|" (test-user:text))
  (check (dictating?)))

(test "text in a read-only buffer: the first character raises as typing does, the rest of the piece goes, dictation stays on"
  (test-user:show! "fixed|")
  (buffers:set-read-only! (views:buffer (layout:selected-view)) #t)
  (let ([reported (test-runner:shown-reports-during (lambda () (say! laptop " more")))])
    (check-equal? 1 (length reported)))
  (check-equal? "fixed|" (test-user:text))
  (check (dictating?)))

(test "a prompt open takes the piece, as typing would, with a leading space dropped at the input's start and after /"
  (test-user:show! "|")
  (test-user:press! "M-x")
  (say! laptop " notes")
  (check-equal? "notes" (minibuffer:input (minibuffer:current-prompt)))
  (test-runner:reports-during (lambda () (test-user:press! "C-g")))
  (test-user:press! "C-x C-f")
  (let ([before (minibuffer:input (minibuffer:current-prompt))])
    (check-equal? "~/" before)
    (say! laptop " notes")
    (check-equal? "~/notes" (minibuffer:input (minibuffer:current-prompt))))
  (test-runner:reports-during (lambda () (test-user:press! "C-g")))
  (check (dictating?)))

(test "a leading space is dropped after an opening bracket or quote; a straight quote opens after a line start, whitespace, a bracket or an opening quote, as electric-quote-mode decides"
  (for-each
    (lambda (before)
      (test-user:show! (string-append before "|"))
      (say! laptop " word")
      (check-equal? (string-append before "word|") (test-user:text)))
    '("(" "[" "{" "“" "‘" "«" "„" "print(\"" "say \"" "say '" "\"" "x\n'" "[\"" "“'"))
  (for-each
    (lambda (before)
      (test-user:show! (string-append before "|"))
      (say! laptop " then")
      (check-equal? (string-append before " then|") (test-user:text)))
    '("\"said\"" "'quoted'" "x)\"")))

(test "with two cursors the piece goes in at each; a selection is replaced as typing replaces it"
  (test-user:show! "a|\nb\n")
  (views:add-cursor! (layout:selected-view)
    (document:position (buffers:document (views:buffer (layout:selected-view))) 3 (document:unit characters)))
  (say! laptop " x")
  (check-equal? "a x|\nb x\n" (test-user:text))
  (let ([after-typing (begin (test-user:show! "one |two") (test-user:press! "C-SPC M-f") (test-user:type! "y") (test-user:text))])
    (test-user:show! "one |two")
    (test-user:press! "C-SPC M-f")
    (say! laptop "y")
    (check-equal? after-typing (test-user:text))))

(test "when another view is selected, later pieces go there"
  (test-user:show! "first|")
  (test-user:press! "C-x 2 C-x o")
  (test-user:show! "second|")
  (say! laptop " here")
  (check-equal? "second here|" (test-user:text))
  (test-user:press! "C-x 1"))

(test "C-c v again stops: the page is told, the recogniser's last words are typed, and the lighter goes"
  (test-user:show! "last|")
  (say! laptop " held| back")
  (test-user:press! laptop "C-c v")
  (check (dictating?))
  (finish-audio! laptop)
  (check-equal? "last held back|" (test-user:text))
  (check-equal? "Stopped dictating" (echo-area:current-message)))

(test "C-c v on a dictation already closing, whose end of audio has not come, stops it at once"
  (start! laptop)
  (let ([number (voice-test:capture laptop)])
    (test-user:press! laptop "C-c v")
    (check (dictating?))
    (test-user:press! laptop "C-c v")
    (check-equal? #f (dictating?))
    (check-equal? (list number number) (stop-calls laptop))
    (check-equal? "Stopped dictating" (echo-area:current-message))))

(test "C-c v on another device moves dictation there"
  (start! laptop)
  (let ([laptop-capture (voice-test:capture laptop)])
    (start! phone)
    (check-equal? (list laptop-capture) (stop-calls laptop))
    (check-equal? 1 (length (voice-test:calls-named phone "voice-start")))
    (test-user:show! "|")
    (say! phone "Phone")
    (check-equal? "Phone|" (test-user:text))
    (stop! phone)))

(test "a page that goes away stops dictation"
  (let ([gone (test-user:open-client)])
    (start! gone)
    (web:close-client! gone)
    (test-user:settle)
    (check-equal? #f (dictating?))
    (check-equal? "Stopped dictating" (echo-area:current-message))))

(test "a problem the page reports stops dictation and says what it was"
  (start! laptop)
  (voice-test:problem! laptop "ended")
  (check-equal? #f (dictating?))
  (check-equal? "The microphone stopped" (echo-area:current-message))
  (start! laptop)
  (voice-test:problem! laptop "insecure")
  (check-equal? #f (dictating?))
  (check-equal? "The browser gives the microphone only to HTTPS and localhost pages" (echo-area:current-message)))

(test "advice on voice-dictation:type changes what is typed"
  (let ([shout (lambda (next client view text) (next client view (string-upcase text)))])
    (advice-add! voice-dictation:type shout)
    (test-user:show! "|")
    (start! laptop)
    (say! laptop "quiet")
    (check-equal? "QUIET|" (test-user:text))
    (advice-remove! voice-dictation:type shout)
    (stop! laptop)))

(test "silence for voice-dictation:silence-stop seconds stops dictation as C-c v does, and says so"
  (check-equal? 30 (options:default voice-dictation:silence-stop))
  (options:set! voice-dictation:silence-stop 0.3)
  (test-user:show! "|")
  (start! laptop)
  (say! laptop "Spoken| last")
  (finish-audio! laptop)
  (check-equal? "Spoken last|" (test-user:text))
  (check-equal? "Stopped dictating after 0.3 s of silence" (echo-area:current-message))
  (options:set! voice-dictation:silence-stop #f))

(test "without a key bound, the message names the command"
  (keys:unbind! keys:global "C-c v")
  (keys:run-as-input laptop voice-dictation:dictate)
  (check-equal? "Dictating… (M-x voice-dictation:dictate to stop)" (echo-area:current-message))
  (keys:bind! keys:global "C-c v" voice-dictation:dictate)
  (stop! laptop))

(test "dictation run by no client, as from init.ss, raises"
  (check-raises (test-runner:raised-with 'voice-dictation:dictate "dictation needs a browser page")
    (voice-dictation:dictate)))

(test "a missing default model is asked about, and dictation does not start"
  (options:unset! voice:model)
  (let ([asked '()])
    (options:set! ask:y-or-n-reader (lambda (q) (set! asked (cons q asked)) #f))
    (test-user:press! laptop "C-c v")
    (check-equal? 1 (length asked))
    (check-equal? #f (dictating?)))
  (voice-test:use-model-file!))

(test "voice-dictation:type checks its arguments"
  (check-raises (test-runner:raised-with 'voice-dictation:type "not a client") (voice-dictation:type 'x (layout:selected-view) "a"))
  (check-raises (test-runner:raised-with 'voice-dictation:type "not a view") (voice-dictation:type laptop 'x "a"))
  (check-raises (test-runner:raised-with 'voice-dictation:type "not a string") (voice-dictation:type laptop (layout:selected-view) 'a)))

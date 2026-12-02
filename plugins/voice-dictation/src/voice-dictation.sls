#!tuna
(import (voice) (editing) (keys) (layout) (views) (buffers) (modes) (timers) (web) (ask) (commands) (options))

(options:define-option silence-stop 30 (lambda (v) (or (not v) (and (real? v) (positive? v) (finite? v))))
  "Seconds without new text after which dictation turns off, or #f for never.")

(define %listening #f)

(define %silence-timer #f)

(define %silent-for #f)

(define %closing? #f)

;; The buffer and anchor where the last piece ended, so punctuation heard
;; after point has moved goes where the words it ends are.
(define %last-end #f)

(modes:define-minor-mode mode
  "Whether a device dictates."
  (state () (and %listening #t))
  (lighter "Dictating"))

(define %closing-punctuation (string->list ".,?!;:…)]}”’»"))

(define (%leading-punctuation text)
  (let loop ([i 0])
    (if (and (fx< i (string-length text)) (memv (string-ref text i) %closing-punctuation)) (loop (fx+ i 1)) i)))

;; The token before a line's first character is a node's opening, whose
;; text is empty, so a line start has no character before it.
(define (%char-before b at)
  (and (fx> at 0)
       (let ([before (buffers:text-between (buffers:document b) (fx- at 1) at)])
         (and (fx> (string-length before) 0) (string-ref before 0)))))

(define %opening (string->list "([{“‘«„"))

;; A straight quote opens where electric-quote-mode takes it to: after a
;; line start, whitespace, an opening bracket or an opening quote.
(define (%space-dropped-after? b at)
  (let ([c (%char-before b at)])
    (or (not c)
        (char-whitespace? c)
        (char=? c #\/)
        (and (memv c %opening) #t)
        (and (memv c '(#\" #\'))
             (let ([d (%char-before b (fx- at 1))])
               (or (not d) (char-whitespace? d) (and (memv d %opening) #t)))))))

(define (%end-for-punctuation view)
  (and %last-end
       (let ([b (car %last-end)] [a (cdr %last-end)])
         (and (buffers:live? b)
              (not (buffers:read-only? b))
              (not (buffers:anchor-deleted? a))
              (not (and (eq? b (views:buffer view)) (fx= (buffers:anchor-position a) (views:point view))))
              %last-end))))

;; A command that raises goes to report, and its run returns no values, so
;; the rest of the piece is dropped as a typist would stop.
(define (%type-chars client view chars)
  (views:call-with-view view
    (lambda ()
      (let loop ([chars chars])
        (when (and (pair? chars)
                   (call-with-values (lambda () (keys:run-as-input client editing:self-insert 1 (car chars)))
                     (lambda results (pair? results))))
          (loop (cdr chars)))))))

(define (type client view text)
  "Types TEXT, heard from CLIENT's microphone, at VIEW's cursors: punctuation at its start goes after the previous piece when point has moved away from it, a leading space is dropped at a line start or after whitespace, / ( [ { or an opening quote, straight quotes included, and each character runs editing:self-insert as CLIENT's input."
  (unless (web:client? client)
    (assertion-violation 'voice-dictation:type "not a client" client))
  (unless (views:view? view)
    (assertion-violation 'voice-dictation:type "not a view" view))
  (unless (string? text)
    (assertion-violation 'voice-dictation:type "not a string" text))
  (let* ([lead (%leading-punctuation text)]
         [end (and (fx> lead 0) (%end-for-punctuation view))]
         [rest (if end (substring text lead (string-length text)) text)])
    (when end
      (let* ([b (car end)] [at (buffers:anchor-position (cdr end))])
        (buffers:replace! b at at (substring text 0 lead))
        (set! %last-end (cons b (buffers:anchor b (fx+ at lead))))))
    (let* ([b (views:buffer view)]
           [rest (if (and b (fx> (string-length rest) 0) (char=? (string-ref rest 0) #\space)
                          (%space-dropped-after? b (views:point view)))
                     (substring rest 1 (string-length rest))
                     rest)])
      (unless (string=? rest "")
        (%type-chars client view (string->list rest))
        (let ([b (views:buffer view)])
          (when b
            (set! %last-end (cons b (buffers:anchor b (views:point view))))))))))

(define (%cancel-silence-timer!)
  (when %silence-timer
    (timers:cancel! %silence-timer)
    (set! %silence-timer #f)))

(define (%start-silence-timer! l)
  (%cancel-silence-timer!)
  (let ([seconds (silence-stop)])
    (when seconds
      (set! %silence-timer
        (timers:run-after seconds
          (lambda ()
            (when (and (eq? l %listening) (not %closing?))
              (set! %closing? #t)
              (set! %silent-for seconds)
              (voice:close-input! l))))))))

(define (%heard l text)
  (when (eq? l %listening)
    (unless %closing? (%start-silence-timer! l))
    (type (voice:listening-client l) (layout:selected-view) text)))

(define (%end-text end)
  (cond
    [(message-condition? end) (condition-message end)]
    [(condition? end) "Dictation failed"]
    [%silent-for (format "Stopped dictating after ~a s of silence" %silent-for)]
    [else "Stopped dictating"]))

(define (%ended l end)
  (when (eq? l %listening)
    (%cancel-silence-timer!)
    (let ([text (%end-text end)])
      (set! %listening #f)
      (set! %silent-for #f)
      (set! %closing? #f)
      (set! %last-end #f)
      (ask:message text))))

(define (%start! client)
  (let* ([cell (box #f)]
         [l (voice:listen-for-text client
              (lambda (text) (%heard (unbox cell) text))
              (lambda (end) (%ended (unbox cell) end)))])
    (when l
      (set-box! cell l)
      (set! %listening l)
      (set! %closing? #f)
      (set! %last-end #f)
      (%start-silence-timer! l)
      (ask:message
        (format "Dictating… (~a to stop)"
          (let ([keys (keys:where-is client dictate)])
            (if (pair? keys) (car keys) "M-x voice-dictation:dictate")))))))

(commands:define-command (dictate)
  "Turns dictation on for the client whose input ran it, or off when it dictates there; off lets the last words in, and a second press while they come stops at once."
  (let ([client (web:current-client)])
    (unless client
      (error 'voice-dictation:dictate "dictation needs a browser page"))
    ;; The end of the audio may never come, so a second press does not wait.
    (cond
      [(not (and %listening (eq? (voice:listening-client %listening) client))) (%start! client)]
      [%closing? (voice:stop! %listening)]
      [else
       (set! %closing? #t)
       (%cancel-silence-timer!)
       (voice:close-input! %listening)])))

;; A prompt, a transient menu, flash, isearch and a terminal's copy mode
;; give C-g a quit of their own, so C-g there quits it and leaves
;; dictation on, as Emacs keeps a keyboard macro being defined when C-g
;; quits the minibuffer.
(define (%quit next)
  (when %listening (voice:stop! %listening))
  (next))

(advice-add! keys:keyboard-quit %quit)

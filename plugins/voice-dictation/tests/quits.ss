(import (tuna) (test) (test-runner) (test-user) (keys) (options) (commands) (layout) (modes) (echo-area) (minibuffer)
        (file-picker) (isearch) (flash) (transient) (voice) (voice-test) (voice-dictation))

(override-set! voice:%start-recognizer voice-test:start-scripted)
(voice-test:use-model-file!)
(options:set! voice-dictation:silence-stop #f)
(keys:bind! keys:global "C-c v" voice-dictation:dictate)
(keys:bind! keys:global "C-c ;" flash:jump)

(transient:define-menu menu "A menu." (title "Menu"))
(transient:add! menu #f (transient:switch "f" "Fast" "--fast"))
(commands:define-command (show-menu) "Shows the menu." (transient:show! menu))
(keys:bind! keys:global "C-c m" show-menu)

(define laptop (test-user:client))

(define (dictating?) (and (member "Dictating" (map modes:lighter (modes:active-minor-modes (layout:selected-view)))) #t))

(define (start!)
  (voice-test:forget-page-calls! laptop)
  (test-user:press! "C-c v")
  (check (dictating?)))

(define (stopped-at-once? key)
  (let ([number (voice-test:capture laptop)])
    (test-runner:reports-during (lambda () (test-user:press! key)))
    (and (not (dictating?))
         (equal? (list number) (voice-test:calls-named laptop "voice-stop")))))

(define (quit-leaves-dictation-on keys key)
  (test-user:press! keys)
  (test-runner:reports-during (lambda () (test-user:press! key)))
  (dictating?))

(test "C-g stops dictation at once, drops what the recogniser still held, and quits as always"
  (test-user:show! "said|")
  (start!)
  (voice-test:say! laptop " typed| held")
  (test-runner:wait-until (lambda () (equal? "said typed|" (test-user:text))))
  (check (stopped-at-once? "C-g"))
  (check-equal? "Quit" (echo-area:current-message))
  (voice-test:end-audio! laptop)
  (test-user:settle)
  (check-equal? "said typed|" (test-user:text)))

(test "ESC stops dictation as C-g does"
  (start!)
  (check (stopped-at-once? "ESC"))
  (check-equal? "Quit" (echo-area:current-message)))

(test "in a prompt, C-g quits the prompt and dictation stays on; a second C-g stops it"
  (start!)
  (check (quit-leaves-dictation-on "C-x C-f" "C-g"))
  (check-equal? #f (minibuffer:current-prompt))
  (check (stopped-at-once? "C-g")))

(test "in a prompt, ESC quits the prompt and dictation stays on"
  (start!)
  (check (quit-leaves-dictation-on "C-x C-f" "ESC"))
  (check-equal? #f (minibuffer:current-prompt))
  (check (stopped-at-once? "C-g")))

(test "C-g in a transient menu, among flash's labels and in isearch quits that, and dictation stays on"
  (test-user:show! "foo fob |for\n")
  (start!)
  (check (quit-leaves-dictation-on "C-c m" "C-g"))
  (check (quit-leaves-dictation-on "C-c ; f" "C-g"))
  (check (quit-leaves-dictation-on "C-s f" "C-g"))
  (check (stopped-at-once? "C-g")))

(import (tuna) (test) (test-runner) (test-user) (keys) (options) (layout) (modes) (echo-area) (terminal) (terminal-test)
        (voice) (voice-test) (voice-dictation))

(override-set! voice:%start-recognizer voice-test:start-scripted)
(voice-test:use-model-file!)
(options:set! voice-dictation:silence-stop #f)
(keys:bind! keys:global "C-c v" voice-dictation:dictate)

(define laptop (test-user:client))

(define (dictating?) (and (member "Dictating" (map modes:lighter (modes:active-minor-modes (layout:selected-view)))) #t))

(define t (terminal-test:shell!))

(test "in a terminal, dictated characters go to its program through the terminal's own typing"
  (terminal-test:show! t)
  (test-user:press! "C-c v")
  (voice-test:say! laptop " echo dictated")
  (terminal-test:wait-for t "$ echo dictated")
  (check (dictating?)))

(test "C-g in the terminal's copy mode leaves copy mode, and dictation stays on"
  (test-user:press! "C-c C-t")
  (check-equal? 'copy (terminal-test:input-mode))
  (test-runner:reports-during (lambda () (test-user:press! "C-g")))
  (check-equal? 'semi-char (terminal-test:input-mode))
  (check (dictating?)))

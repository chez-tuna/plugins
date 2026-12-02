(import (tuna) (test-runner) (processes) (pi) (test-pi) (pi-test))

(define chat (pi-test:started (getenv "HOME") "kept-session"))
(define f (pi-test:fake chat))

(define (shows-reply? text)
  (exists (lambda (item) (and (eq? (car item) 'reply) (equal? (list-ref item 4) (list (list 'text text)))))
          (pi-test:transcript chat)))

(test-pi:say! f (test-pi:ui-request "q1" "confirm" '("title" . "First?")))
(test-runner:wait-until (lambda () (pair? (pi:chat-dialogs chat))))
(pi:answer! chat (car (pi:chat-dialogs chat)) #t)
(test-pi:say! f (test-pi:ui-request "q2" "confirm" '("title" . "Second?"))
  (test-pi:event "agent_start")
  (test-pi:event "message_start" (cons "message" (test-pi:user-message "hi")))
  (test-pi:event "message_end" (cons "message" (test-pi:user-message "hi")))
  (test-pi:event "message_start" (cons "message" (test-pi:assistant-message "pending")))
  (test-pi:update '(("type" . "text_start") ("contentIndex" . 0)))
  (test-pi:update '(("type" . "text_delta") ("contentIndex" . 0) ("delta" . "Hel"))))
(test-runner:wait-until
  (lambda () (and (shows-reply? "Hel") (equal? '("q2") (map pi:dialog-id (pi:chat-dialogs chat))))))
(call-with-output-file "pi-pid" (lambda (p) (write (processes:pid (pi:chat-process chat)) p)))

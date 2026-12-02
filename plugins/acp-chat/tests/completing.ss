(import (tuna) (test) (test-user) (test-runner) (chat) (chat-picker) (acp) (acp-chat) (acp-test) (chat-test)
        (chat-picker-test picking) (acp-chat-test))

(define project (string-append (getenv "HOME") "/src/tuna"))

(system (string-append "mkdir -p " project "/lib && git init -q " project))

(call-with-output-file (string-append project "/lib/a.txt") (lambda (p) (put-string p "one\n")))

(define s (acp-chat-test:shown (string-append project "/")))

(test "TAB completes @ and a path from the files of the chat folder's project"
  (test-user:type! "see @l")
  (test-user:press! "TAB")
  (chat-picker-test/picking:settled)
  (check-equal? '("lib/" "lib/a.txt") (chat-picker-test/picking:texts))
  (test-user:press! "C-g")
  (chat:set-prompt! s ""))

(test "TAB completes / at the prompt's start from the agent's commands, with their descriptions"
  (acp-chat-test:to-prompt! s)
  (test-user:type! "/re")
  (test-user:press! "TAB")
  (chat-picker-test/picking:settled)
  (check-equal? '(("/review" (shadow . "Review the changes"))) (chat-picker-test/picking:rows))
  (test-user:press! "C-g"))

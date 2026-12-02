(import (tuna) (test) (test-user) (test-runner) (buffers) (views) (chat) (acp) (acp-chat) (acp-test) (acp-test fake)
        (chat-test) (acp-chat-test))

(define home (getenv "HOME"))

(define s (acp-chat-test:shown home))

(define (prompt-requests) (length (acp-chat-test:requests s "session/prompt")))

(define (in-prompt?) (= (views:point (chat-test:view)) (chat:prompt-end s)))

(define (working) (test-runner:wait-until (lambda () (eq? 'working (acp:session-activity s)))))

(define (reply-shown text) (test-runner:wait-until (lambda () (member (list 'reply text) (acp-test:transcript s)))))

(define (idle)
  (acp-test:idle s)
  (test-user:settle))

(define (send! text)
  (test-user:type! text)
  (test-user:press! "RET"))

(test "RET sends the prompt: the turn starts, your message shows, the reply streams in as Markdown, and point stays in the prompt"
  (send! "(say \"m1\" \"A **bold** reply\") (gate \"first\")")
  (working)
  (reply-shown "A **bold** reply")
  (test-user:settle)
  (check-equal? '("(say \"m1\" \"A bold reply\") (gate \"first\")") (acp-chat-test:texts "chat-user-message"))
  (check-equal? '("A bold reply") (acp-chat-test:texts "chat-reply"))
  (check (pair? (test-user:elements (car (acp-chat-test:elements "chat-reply")) "markdown-strong")))
  (check (in-prompt?))
  (check-equal? "Fake · Default · Manual · working" (acp-chat-test:status)))

(test "RET while the agent works sends the text at once, shown in the queue tagged Steer until the prompt before it is answered, then as your message with its reply below"
  (let ([before (prompt-requests)])
    (send! "(say \"m2\" \"Second\")")
    (test-runner:wait-until (lambda () (= (+ before 1) (prompt-requests))))
    (test-user:settle)
    (check-equal? '("Steer (say \"m2\" \"Second\")") (acp-chat-test:texts "chat-queued"))
    (check-equal? "Fake · Default · Manual · working · 1 queued" (acp-chat-test:status))
    (acp-test/fake:open-gate! "first")
    (idle)
    (check-equal? '() (acp-chat-test:texts "chat-queued"))
    (check-equal? '("A bold reply" "Second") (acp-chat-test:texts "chat-reply"))
    (check-equal? 2 (length (acp-chat-test:texts "chat-user-message")))))

(test "M-RET holds the text for the turn's end, tagged Follow-up, and sends it as its own turn after the running one"
  (send! "(say \"m3\" \"Third\") (gate \"third\")")
  (reply-shown "Third")
  (let ([before (prompt-requests)])
    (test-user:type! "(say \"m4\" \"Fourth\")")
    (test-user:press! "M-RET")
    (test-user:settle)
    (check-equal? '("Follow-up (say \"m4\" \"Fourth\")") (acp-chat-test:texts "chat-queued"))
    (check-equal? before (prompt-requests))
    (acp-test/fake:open-gate! "third")
    (test-runner:wait-until (lambda () (member '(reply "Fourth") (acp-test:transcript s))))
    (idle)
    (check-equal? (+ before 1) (prompt-requests))))

(test "C-RET while the agent works steers: the text goes with the steering request, shows as your message at once, and held follow-ups stay held"
  (send! "(say \"m5\" \"Long\") (gate \"steered\") (say \"m5\" \" never\")")
  (reply-shown "Long")
  (test-user:type! "held")
  (test-user:press! "M-RET")
  (test-user:type! "(say \"m6\" \"Steered\") (gate \"after-steer\")")
  (test-user:press! "C-RET")
  (test-runner:wait-until (lambda () (pair? (acp-chat-test:requests s "_session/steering"))))
  (let ([params (cdr (assoc "params" (car (acp-chat-test:requests s "_session/steering"))))])
    (check-equal? '(("steering" ("idleBehavior" . "promptRequired"))) (cdr (assoc "_meta" params))))
  (test-runner:wait-until (lambda () (member '(user "(say \"m6\" \"Steered\") (gate \"after-steer\")") (acp-test:transcript s))))
  (test-user:settle)
  (check-equal? '("Follow-up held") (acp-chat-test:texts "chat-queued")))

(test "M-<up> brings the follow-ups back to the prompt, and texts the agent already has stay with it"
  (send! "(say \"m7\" \"Queued\")")
  (test-user:settle)
  (check-equal? '("Steer (say \"m7\" \"Queued\")" "Follow-up held") (acp-chat-test:texts "chat-queued"))
  (test-user:press! "M-<up>")
  (test-user:settle)
  (check-equal? "held" (chat-test:prompt-text s))
  (check-equal? '("Steer (say \"m7\" \"Queued\")") (acp-chat-test:texts "chat-queued"))
  (chat:set-prompt! s "")
  (acp-test/fake:open-gate! "after-steer")
  (reply-shown "Queued")
  (idle))

(test "a steering request the agent refuses brings the text back, with a notice giving the agent's reason"
  (send! "(say \"m7\" \"Busy\") (gate \"refused\")")
  (reply-shown "Busy")
  (test-user:type! "(fail -32603 \"Steering failed\")")
  (test-user:press! "C-RET")
  (test-runner:wait-until (lambda () (member '("warning" "Fake refused the prompt: Steering failed") (acp-chat-test:notices))))
  (check-equal? "(fail -32603 \"Steering failed\")" (chat-test:prompt-text s))
  (chat:set-prompt! s "")
  (acp-test/fake:open-gate! "refused")
  (idle))

(test "a thought shows unfolded while it is written and folded once the reply goes on"
  (send! "(think \"m8\" \"Pondering\") (gate \"thought\") (say \"m8\" \"Answer\")")
  (test-runner:wait-until (lambda () (member '(thought "Pondering") (acp-test:transcript s))))
  (test-user:settle)
  (check-equal? '(#t) (acp-chat-test:opens "chat-thinking"))
  (check-equal? '("Thinking…Pondering") (acp-chat-test:texts "chat-thinking"))
  (acp-test/fake:open-gate! "thought")
  (idle)
  (check-equal? '(#f) (acp-chat-test:opens "chat-thinking"))
  (check-equal? '("Thinking") (acp-chat-test:texts "chat-thinking")))

(test "a reply's text after a tool call is an item of its own below the call, and the turn's end-turn stop is on the reply that ended it"
  (send! "(say \"m9\" \"Before\") (tool \"x1\" \"Read a.txt\" \"read\") (done \"x1\") (say \"m9\" \"After\")")
  (idle)
  (let ([b (chat:buffer s)])
    (check (< (acp-chat-test:last-position-of b "Before") (acp-chat-test:last-position-of b "Read a.txt")
              (acp-chat-test:last-position-of b "After"))))
  (check-equal? (acp:stop end-turn) (acp:session-last-stop s))
  (let ([replies (acp-chat-test:elements "chat-reply")])
    (check-equal? '(#f "end-turn")
      (map (lambda (e) (test-user:element-attribute e "data-stop")) (list-tail replies (- (length replies) 2))))))

(test "the status shows the share of context used and the cost; the agent's title for the session leaves the buffer's name"
  (let ([name (buffers:name (chat:buffer s))])
    (send! "(usage 25284 1000000 0.41) (title \"Notes\")")
    (idle)
    (check-equal? "Fake · Default · Manual · idle · 3% · $0.41" (acp-chat-test:status))
    (check-equal? "Notes" (acp:session-title s))
    (check-equal? name (buffers:name (chat:buffer s)))))

(test "the agent's commands are the chat's, and a prompt starting with / goes to the agent as text"
  (check-equal? '(("compact" . "Compact the session") ("review" . "Review the changes")) (chat:commands s))
  (send! "/review now")
  (idle)
  (check-equal? '(("type" . "text") ("text" . "/review now"))
    (vector-ref (cdr (assoc "prompt" (cdr (assoc "params" (car (reverse (acp-chat-test:requests s "session/prompt"))))))) 0)))

(test "C-c C-k ends the turn as cancelled: a waiting permission is answered cancelled, the reply keeps what arrived, a notice says so, and the queue comes back to the prompt"
  (send! "(say \"m10\" \"Partial\") (tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\") (gate \"never\")")
  (acp-test:permission s "t1")
  (send! "steered text")
  (test-user:type! "held text")
  (test-user:press! "M-RET")
  (test-user:press! "C-c C-k")
  (test-runner:wait-until (lambda () (equal? "steered text\nheld text" (chat-test:prompt-text s))))
  (idle)
  (check-equal? (acp:stop cancelled) (acp:session-last-stop s))
  (check-equal? "Partial" (car (reverse (acp-chat-test:texts "chat-reply"))))
  (check-equal? "cancelled" (test-user:element-attribute (car (reverse (acp-chat-test:elements "chat-reply"))) "data-stop"))
  (check-equal? '("info" "Cancelled") (car (reverse (acp-chat-test:notices))))
  (check-equal? '("t1 cancelled") (acp-test/fake:answers (acp-test:agent-pid s)))
  (chat:set-prompt! s ""))

(test "C-c C-k while the agent is idle says so"
  (acp-chat-test:to-prompt! s)
  (check-equal? '("Fake is not working") (chat-test:press! "C-c C-k")))

(test "a prompt the agent answers with an error comes back to the prompt, a notice gives the error, and the last stop is error"
  (send! "(fail -32603 \"Internal error: overloaded\")")
  (test-runner:wait-until (lambda () (equal? "(fail -32603 \"Internal error: overloaded\")" (chat-test:prompt-text s))))
  (idle)
  (check-equal? (acp:stop error) (acp:session-last-stop s))
  (check-equal? '("error" "Internal error: overloaded") (car (reverse (acp-chat-test:notices))))
  (chat:set-prompt! s ""))

(acp-chat-test:define-agent! 'plain "Plain" '("ACP_FAKE_PLAIN" . "1"))

(define p (acp:start 'plain home))

(acp-test:idle p)

(chat:show! p)

(test "an agent that takes no prompt into a running turn gets RET's text at the turn's end, as a follow-up, and C-RET is refused with the text kept"
  (send! "(say \"p1\" \"Busy\") (gate \"plain\")")
  (test-runner:wait-until (lambda () (member '(reply "Busy") (acp-test:transcript p))))
  (send! "(say \"p2\" \"Later\")")
  (test-user:settle)
  (check-equal? '("Follow-up (say \"p2\" \"Later\")") (acp-chat-test:texts "chat-queued"))
  (check-equal? 1 (length (acp-chat-test:requests p "session/prompt")))
  (test-user:type! "now")
  (test-user:press! "C-RET")
  (test-user:settle)
  (check-equal? '("warning" "Plain takes no text into a running turn") (car (reverse (acp-chat-test:notices))))
  (check-equal? "now" (chat-test:prompt-text p))
  (acp-test/fake:open-gate! "plain")
  (test-runner:wait-until (lambda () (member '(reply "Later") (acp-test:transcript p))))
  (acp-test:idle p))

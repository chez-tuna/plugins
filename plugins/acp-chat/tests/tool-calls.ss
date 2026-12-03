(import (tuna) (test) (test-user) (test-runner) (tables) (buffers) (document) (views) (layout) (layout-split) (files) (undo) (echo-area)
        (chat) (acp) (acp-chat) (acp-test) (acp-test fake) (chat-test) (acp-chat-test))

(define home (getenv "HOME"))

(define notes (string-append home "/notes.txt"))

(define (write-file! text) (call-with-output-file notes (lambda (p) (put-string p text)) 'replace))

(write-file! "apple\nbanana\ncherry\n")

(define file-buffer (files:visit notes))

(define s (acp-chat-test:shown home))

(define (text b) (chat-test:text b))

(define (idle)
  (acp-test:idle s)
  (test-user:settle))

(define (edit-script id old new gate)
  (format "(edit ~s \"Edit notes.txt\" ~s 2 ~s ~s) (gate ~s) (write ~s ~s) (done ~s) (say ~s \"Edited\")"
          id notes old new gate notes (string-append "apple\n" new "\ncherry\n") id (string-append "after-" id)))

(define (send! text)
  (acp-chat-test:to-prompt! s)
  (test-user:type! text)
  (test-user:press! "RET"))

(define (tool-call-shown id)
  (test-runner:wait-until (lambda () (exists (lambda (i) (and (acp:tool-call? i) (equal? id (acp:tool-call-id i)))) (acp:session-transcript s))))
  (test-user:settle))

(test "a tool call shows folded: its title, + and - line counts for an edit, and its state; while it runs, the last line of its output"
  (send! (edit-script "e1" "banana" "berry" "edit"))
  (tool-call-shown "e1")
  (check-equal? '("Edit notes.txt · +1 -1 · pending") (acp-chat-test:texts "chat-tool-call"))
  (check-equal? '("pending") (map (lambda (e) (test-user:element-attribute e "data-state")) (acp-chat-test:elements "chat-tool-call")))
  (check-equal? '(#f) (acp-chat-test:opens "chat-tool-call"))
  (acp-test/fake:open-gate! "edit")
  (idle)
  (send! "(tool \"r1\" \"Run tests\" \"execute\") (running \"r1\") (output \"r1\" \"line one\\nline two\") (gate \"run\") (done \"r1\")")
  (test-runner:wait-until
    (lambda () (exists (lambda (i) (and (acp:tool-call? i) (equal? "r1" (acp:tool-call-id i)) (pair? (acp:tool-call-content i))))
                       (acp:session-transcript s))))
  (test-user:settle)
  (check-equal? "Run tests · runningline two" (car (reverse (acp-chat-test:texts "chat-tool-call"))))
  (check-equal? "Fake · Default · Manual · running Execute" (acp-chat-test:status))
  (acp-test/fake:open-gate! "run")
  (idle)
  (check-equal? "Run tests" (car (reverse (acp-chat-test:texts "chat-tool-call")))))

(test "TAB on a tool call unfolds its input, its output and each diff's removed and added lines"
  (acp-chat-test:at-last! s "Edit notes.txt")
  (test-user:press! "TAB")
  (test-user:settle)
  (check-equal? #t (car (acp-chat-test:opens "chat-tool-call")))
  (check-equal? (list (format "{\"file_path\":~s}" notes)) (map test-user:element-text (test-user:elements (car (acp-chat-test:elements "chat-tool-call")) "chat-output")))
  (check-equal? '("banana") (acp-chat-test:texts "chat-removed"))
  (check-equal? '("berry") (acp-chat-test:texts "chat-added"))
  (acp-chat-test:at-last! s "Run tests")
  (test-user:press! "TAB")
  (test-user:settle)
  (check-equal? '("line one" "line two")
    (map test-user:element-text (test-user:elements (car (test-user:elements (cadr (acp-chat-test:elements "chat-tool-call")) "chat-output")) "line"))))

(test "an edit the agent reports done reverts an unmodified buffer visiting the file, as one undoable edit"
  (check-equal? "apple\nberry\ncherry\n" (text file-buffer))
  (layout:switch-to-buffer file-buffer)
  (test-user:press! "C-/")
  (check-equal? "apple\nbanana\ncherry\n" (text file-buffer))
  (files:revert-from-file file-buffer)
  (chat:show! s))

(test "RET on a tool call with a location opens its file in another view at the location's line, the chat kept"
  (acp-chat-test:at-last! s "Edit notes.txt")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (eq? file-buffer (views:buffer (chat-test:view)))))
  (check-equal? 2 (document:line (buffers:document file-buffer) (views:point (chat-test:view))))
  (check (memq (chat:buffer s) (map views:buffer (layout:views))))
  (layout:reset-layout)
  (chat:show! s))

(test "an edit of a file whose buffer has unsaved changes leaves the buffer, with a notice naming the agent"
  (buffers:insert! file-buffer 1 "x")
  (send! (edit-script "e2" "berry" "blueberry" "edit2"))
  (tool-call-shown "e2")
  (acp-test/fake:open-gate! "edit2")
  (idle)
  (test-runner:wait-until
    (lambda () (member '("warning" "notes.txt has unsaved changes, so Fake's edit of its file is not shown in it") (acp-chat-test:notices))))
  (check-equal? "xapple\nberry\ncherry\n" (text file-buffer)))

(test "a session opened again takes the edits in its history as done long ago: it reverts no buffer"
  (files:revert-from-file file-buffer)
  (write-file! "changed on disk\n")
  (let ([id (acp:session-id s)])
    (acp:close! s)
    (let ([loaded (acp:start 'fake home id)])
      (acp-test:idle loaded)
      (chat:show! loaded)
      (test-user:settle)
      (check-equal? 3 (length (acp-chat-test:texts "chat-tool-call")))
      (check-equal? "apple\nblueberry\ncherry\n" (text file-buffer))
      (set! s loaded))))

(test "the agent's plan shows above the prompt, below the queue, each update replacing it; it folds as the conversation's blocks do, to its first entry not done and a count"
  (send! "(plan (\"Read\" \"completed\") (\"Edit\" \"in_progress\") (\"Test\" \"pending\")) (gate \"plan\")")
  (test-runner:wait-until (lambda () (pair? (acp:session-plan s))))
  (test-user:settle)
  (check-equal? '("Plan · 1 of 3 done✓ Read→ Edit○ Test") (acp-chat-test:texts "acp-chat-plan"))
  (check-equal? '("completed" "in-progress" "pending")
    (map (lambda (e) (test-user:element-attribute e "data-status")) (acp-chat-test:elements "acp-chat-plan-entry")))
  (let ([b (chat:buffer s)])
    (check (< (chat-test:position-of b "Edit notes.txt" 0) (chat-test:position-of b "Plan · " 0) (chat:prompt-start s))))
  (check (tables:ref chat:block-kinds acp-chat:plan #f))
  (test-user:press! "C-c C-o")
  (check-equal? '(("Plan · 1 of 3 done→ Edit") (#f #f #f)) (list (acp-chat-test:texts "acp-chat-plan") (acp-chat-test:opens "chat-tool-call")))
  (test-user:press! "C-c C-o")
  (check-equal? '(#t #t #t) (acp-chat-test:opens "chat-tool-call"))
  (check-equal? '("Plan · 1 of 3 done✓ Read→ Edit○ Test") (acp-chat-test:texts "acp-chat-plan"))
  (acp-chat-test:at! s "Plan · ")
  (test-user:press! "TAB")
  (test-user:settle)
  (check-equal? '("Plan · 1 of 3 done→ Edit") (acp-chat-test:texts "acp-chat-plan"))
  (acp-test/fake:open-gate! "plan")
  (idle)
  (send! "(plan (\"Read\" \"completed\") (\"Edit\" \"completed\") (\"Test\" \"completed\"))")
  (idle)
  (check-equal? '("Plan · 3 of 3 done") (acp-chat-test:texts "acp-chat-plan"))
  (acp-chat-test:at! s "Plan · ")
  (test-user:press! "TAB")
  (test-user:settle)
  (check-equal? '("Plan · 3 of 3 done✓ Read✓ Edit✓ Test") (acp-chat-test:texts "acp-chat-plan")))

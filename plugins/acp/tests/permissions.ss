(import (tuna) (test) (test-runner) (hooks) (acp) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define activities '())

(hooks:add! acp:activity-changed (lambda (s old new) (set! activities (cons new activities))))

(define asked '())

(define (allow-edits s p)
  (set! asked (cons (acp:tool-call-title (acp:permission-tool-call p)) asked))
  (and (eq? (acp:tool-call-kind (acp:permission-tool-call p)) (acp:tool-kind edit))
       (acp-test:option-of p (acp:permission-kind allow-always))))

(define (pass s p) #f)

(define s (acp-test:started (getenv "HOME")))

(test "an entry of acp:permission-responders that returns an option answers the permission: no question waits, and the session never shows waiting"
  (hooks:add! acp:permission-responders pass)
  (hooks:add! acp:permission-responders allow-edits)
  (set! activities '())
  (acp-test:turn! s "(tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\") (say \"m1\" \"Edited\")")
  (check-equal? '("Edit notes.txt") asked)
  (check-equal? '("t1 allow-always") (acp-test/fake:answers (acp-test:agent-pid s)))
  (check-equal? '(working idle) (reverse activities))
  (check-equal? '() (acp:session-permissions s))
  (check-equal? '(tool "t1" done) (assoc 'tool (acp-test:transcript s)))
  (hooks:remove! acp:permission-responders allow-edits))

(test "with no answer from a responder the permission waits, with the tool call, its diff and options; acp:answer-permission! answers it once"
  (acp:send! s "(tool \"t2\" \"Edit notes.txt\" \"edit\") (ask \"t2\") (say \"m2\" \"Rejected\")")
  (let ([p (acp-test:permission s "t2")])
    (check-equal? 'waiting (acp:session-activity s))
    (check (acp:permission? p))
    (check (string? (acp:permission-id p)))
    (check-equal? '(("Yes" allow-once) ("Always" allow-always) ("No" reject-once))
      (map (lambda (o) (list (acp:permission-option-name o) (acp:permission-option-kind o))) (acp:permission-options p)))
    (let ([call (acp:permission-tool-call p)])
      (check-equal? '("Edit notes.txt" edit) (list (acp:tool-call-title call) (acp:tool-call-kind call)))
      (check-equal? '(("/tmp/notes.txt" "apple" "pear"))
        (map (lambda (d) (list (acp:diff-path d) (acp:diff-old-text d) (acp:diff-new-text d)))
             (filter acp:diff? (acp:tool-call-content call)))))
    (acp:answer-permission! s p (acp-test:option-of p (acp:permission-kind reject-once)))
    (acp:answer-permission! s p (acp-test:option-of p (acp:permission-kind allow-once)))
    (acp-test:idle s)
    (check-equal? '("t1 allow-always" "t2 reject") (acp-test/fake:answers (acp-test:agent-pid s)))
    (check-equal? '() (acp:session-permissions s))
    (check-equal? '("t2" failed) (assoc "t2" (map cdr (filter (lambda (d) (eq? (car d) 'tool)) (acp-test:transcript s)))))))

(test "a permission answered #f is answered cancelled"
  (acp:send! s "(tool \"t3\" \"Edit notes.txt\" \"edit\") (ask \"t3\")")
  (let ([p (acp-test:permission s "t3")])
    (acp:answer-permission! s p #f)
    (acp-test:idle s)
    (check-equal? "t3 cancelled" (car (reverse (acp-test/fake:answers (acp-test:agent-pid s)))))))

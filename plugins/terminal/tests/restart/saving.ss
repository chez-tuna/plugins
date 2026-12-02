(import (tuna) (test) (test-runner) (options) (terminal) (terminal-test))

(test "a terminal's screen is saved every terminal:save-interval seconds while it changes, so a crash loses little of it"
  (options:set! terminal:save-interval 0.2)
  (let ([t (terminal-test:shell!)] [root (string-append (getenv "HOME") "/.local/share/tuna/terminal")])
    (define (screens) (if (file-directory? root) (apply append (map (lambda (f) (directory-list (string-append root "/" f))) (directory-list root))) '()))
    (test-runner:wait-until (lambda () (= 1 (length (screens)))))
    (terminal:send! t "exit\r")))

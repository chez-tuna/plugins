#!tuna
(import (tuna) (options) (tables) (keys) (buffers) (document) (views) (chat) (acp) (acp-chat) (test-user) (test-runner) (acp-test)
        (acp-test fake) (chat-test))

(define (shown directory)
  (let ([s (acp-test:started directory)])
    (chat:show! s)
    (test-user:settle)
    s))

(define (elements class) (test-user:elements (test-user:screen) class))

(define (texts class) (map test-user:element-text (elements class)))

(define (opens class) (map (lambda (e) (and (test-user:element-attribute e "data-open") #t)) (elements class)))

(define (notices)
  (map (lambda (e) (list (test-user:element-attribute e "data-level") (test-user:element-text e))) (elements "chat-notice")))

(define (status) (chat:show-status (chat-test:view)))

(define (at! s string) (chat-test:at! (chat:buffer s) string))

;; The script a test sends the stand-in agent names what it will show, so
;; the drawn text comes after your message that holds it.
(define (last-position-of b string)
  (let* ([t (chat-test:text b)] [n (string-length string)])
    (let loop ([i (- (string-length t) n)])
      (cond
        [(< i 0) (assertion-violation 'acp-chat-test:last-position-of "not in the buffer" string)]
        [(string=? (substring t i (+ i n)) string) (document:position (buffers:document b) i (document:unit characters))]
        [else (loop (- i 1))]))))

(define (at-last! s string) (views:set-point! (chat-test:view) (last-position-of (chat:buffer s) string)))

(define (to-prompt! s) (views:set-point! (chat-test:view) (chat:prompt-end s)))

(define (minibuffer-text)
  (let ([b (buffers:find " *Minibuf*")])
    (and b (let ([t (chat-test:text b)]) (substring t 0 (- (string-length t) 1))))))

(define (define-agent! name title . environment)
  (tables:set! acp:agents name (acp:agent title (acp-test/fake:command) [environment environment])))

(define (requests s method)
  (filter (lambda (m) (equal? method (cdr (assoc "method" m))))
          (filter (lambda (m) (assoc "method" m)) (acp-test/fake:received (acp-test:agent-pid s)))))

(acp-test:use-fake!)

(options:set! acp-chat:agent 'fake)

(keys:bind! keys:global "C-c a a" acp-chat:open)

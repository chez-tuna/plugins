(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (layout) (buffers) (document))

(define page (test-browser:open (page-options [width 800] [height 500] [color-scheme (color-scheme light)])))

(define (cdp method . parameters)
  (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(define (field alist name) (cdr (assoc name alist)))

;; queryObjects collects garbage first, so the count is of controllers
;; something still holds.
(define (live-abort-controllers)
  (let* ([prototype (field (field (cdp "Runtime.evaluate" (cons "expression" "AbortController.prototype")) "result") "objectId")]
         [objects (field (field (cdp "Runtime.queryObjects" (cons "prototypeObjectId" prototype)) "objects") "objectId")])
    (field (field (cdp "Runtime.callFunctionOn" (cons "objectId" objects)
                       (cons "functionDeclaration" "function () { return this.length; }") (cons "returnByValue" #t))
                  "result")
           "value")))

(define b (buffers:make "screens" "0\n"))

(layout:switch-to-buffer b)

(define (screens! n)
  (do ([i 0 (fx+ i 1)]) ((fx= i n))
    (buffers:replace! b 1 (- (document:length (buffers:document b)) 2) (number->string i))
    (test-browser:wait-for-applied page)))

(test "a page keeps nothing for each screen it has confirmed, however many it is sent"
  (screens! 20)
  (let ([before (live-abort-controllers)])
    (screens! 200)
    (check (< (- (live-abort-controllers) before) 20))))

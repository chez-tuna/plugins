(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (buffers) (layout) (layout-split) (haml)
        (ask) (keys) (commands) (transient) (echo-area))

(define page (test-browser:open (page-options [width 900] [height 600] [color-scheme (color-scheme light)])))

(define (js expression)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" expression) (cons "returnByValue" #t)))))])
    (cond
      [(assoc "exceptionDetails" answer) => (lambda (e) (error 'js "the page raised" expression (cdr e)))]
      [else (let ([v (assoc "value" (cdr (assoc "result" answer)))]) (and v (cdr v)))])))

(define (draw-cell node view) (haml (:div "cell")))

(buffers:define-kind cell (content atom) (draw draw-cell))

;; The grid fills its lines' element, as a dashboard does.
(define (draw-grid node view)
  (haml (:div.views-test-fill ([style "block-size: 100%; box-sizing: border-box; overflow: hidden"])
          (views:draw-children view node))))

(buffers:define-kind grid (content nodes) (whole) (draw draw-grid))

(test "a view drawing a whole root is filled by it, draws no spacer, and does not scroll"
  (layout:switch-to-buffer (buffers:make (buffers:free-name "fill") (apply grid '() (map (lambda (i) (cell '())) (iota 200)))))
  (test-browser:wait-for-applied page)
  (let ([view "document.querySelector('.views-test-fill').closest('.view')"])
    (check-equal? 0 (js "document.querySelectorAll('.view-spacer').length"))
    (check-equal? (js (string-append view ".clientHeight"))
                  (js (string-append "Math.round(" view ".querySelector('.view-lines').getBoundingClientRect().height)")))
    (check-equal? (js (string-append view ".clientHeight")) (js (string-append view ".scrollHeight")))))

(test "the echo area keeps its content's height"
  (ask:message "a message")
  (test-browser:wait-for-applied page)
  (let ([view "document.querySelector('.echo-area-message').closest('.view')"])
    (check (> (js (string-append view ".clientHeight")) 10))
    (check-equal? (js (string-append view ".clientHeight")) (js (string-append view ".scrollHeight")))))

(transient:define-menu probe-menu "A menu to measure.")

(commands:define-command (probe-command) "Does nothing." (void))

(transient:add! probe-menu "Group"
  (transient:command "a" "First" probe-command)
  (transient:command "b" "Second" probe-command)
  (transient:command "c" "Third" probe-command))

(commands:define-command (show-probe-menu) "Shows the menu." (transient:show! probe-menu))

(keys:bind! keys:global "C-c m" show-probe-menu)

(test "a transient palette keeps its content's height"
  (test-browser:press! page "C-c m")
  (let ([view "document.querySelector('.transient-menu').closest('.view')"])
    (check (> (js (string-append view ".clientHeight")) 40))
    (check-equal? (js (string-append view ".clientHeight")) (js (string-append view ".scrollHeight"))))
  (test-browser:press! page "C-g"))

(test "a split part sized by its content keeps its content's height"
  (let ([b (buffers:make (buffers:free-name "content") "one\ntwo\nthree\n")])
    (layout:display-buffer b (layout-split:display-at-side (layout:direction up) 50 'content))
    (test-browser:wait-for-applied page)
    (let ([view (string-append "[...document.querySelectorAll('.view')].find((v) => v.textContent.includes('three'))")])
      (check (> (js (string-append view ".clientHeight")) 30))
      (check-equal? (js (string-append view ".clientHeight")) (js (string-append view ".scrollHeight"))))))

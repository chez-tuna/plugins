(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (charts) (charts-test) (metrics) (buffers)
        (document) (views) (layout) (options) (design-tokens) (modus))

;; Points older than the retention go, so the history the chart draws
;; stops growing within the test.
(options:set! metrics:retention '((raw 4)))
(options:set! charts:interval 0.02)

(define loads
  (charts:chart
    (series (lambda () (list (charts:series "" charts-test:load #f))))))

(define page (test-browser:open (page-options [width 1000] [height 700] [color-scheme (color-scheme light)])))

(define (js expression)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" expression) (cons "returnByValue" #t) (cons "awaitPromise" #t)))))])
    (cond
      [(assoc "exceptionDetails" answer) => (lambda (e) (error 'js "the page raised" expression (cdr e)))]
      [else (let ([v (assoc "value" (cdr (assoc "result" answer)))]) (and v (cdr v)))])))

(define (drawn-points)
  (js "(async () => {
         const src = document.querySelector('script[src*=\"/charts.js\"]').src;
         const echarts = await import(new URL('vendor/echarts.esm.min.js', src).href);
         const chart = echarts.getInstanceByDom(document.querySelector('charts-chart .charts-canvas'));
         return chart.getOption().series.reduce((n, s) => n + s.data.length, 0); })()"))

(define (server-heap)
  (test-runner:collect-garbage)
  (bytes-allocated))

(test "a chart drawn for many readings makes no edit; Tuna's heap stays level and the page draws only the points kept"
  (let ([b (buffers:make (buffers:free-name "drawn") "")])
    (buffers:insert! b 1 (charts:atom '()))
    (charts:set-chart! b (document:token (buffers:document b) 1) loads)
    (layout:switch-to-buffer b)
    (charts-test:wait-for-readings 300)
    (test-browser:wait-for-applied page)
    (let ([version (buffers:version b)] [before (server-heap)] [points (drawn-points)])
      (charts-test:wait-for-readings 600)
      (test-browser:wait-for-applied page)
      (check-equal? version (buffers:version b))
      (check (< (- (server-heap) before) 2000000))
      (check (< (drawn-points) (* 2 points)))
      (check-equal? 1 (js "document.querySelectorAll('charts-chart canvas').length")))
    (buffers:kill! b)))

(test "a killed chart buffer a page drew is collected while the page stays open"
  (let ([shown (weak-cons (buffers:make (buffers:free-name "drawn") "") '())])
    (buffers:insert! (car shown) 1 (charts:atom '()))
    (charts:set-chart! (car shown) (document:token (buffers:document (car shown)) 1) loads)
    (layout:switch-to-buffer (car shown))
    (test-browser:wait-for-applied page)
    (charts-test:wait-for-readings 5)
    (test-browser:wait-for-applied page)
    (buffers:kill! (car shown))
    (test-browser:wait-for-applied page)
    (test-runner:wait-until
      (lambda ()
        (test-runner:collect-garbage)
        (bwp-object? (car shown))))))

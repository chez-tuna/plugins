(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (monitor) (monitor-test) (charts) (machine) (metrics)
        (buffers) (views) (layout) (options) (design-tokens) (modus))

(options:set! metrics:retention '((raw 4)))
(monitor-test:use-fixtures!)
(options:set! charts:interval 0.2)

(define page (test-browser:open (page-options [width 1600] [height 900] [color-scheme (color-scheme light)])))

(define (js-on page expression)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" expression) (cons "returnByValue" #t) (cons "awaitPromise" #t)))))])
    (cond
      [(assoc "exceptionDetails" answer) => (lambda (e) (error 'js "the page raised" expression (cdr e)))]
      [else (let ([v (assoc "value" (cdr (assoc "result" answer)))]) (and v (cdr v)))])))

(define (js expression) (js-on page expression))

(define (columns-on page)
  (js-on page "getComputedStyle(document.querySelector('.monitor-grid')).gridTemplateColumns.split(' ').length"))

(define (toggle title)
  (find (lambda (e) (string=? title (test-browser:call (lambda () (element-text e)))))
        (test-browser:call (lambda () (page-query page ".monitor-panel-toggle")))))

(define (view) (monitor-test:view))

(monitor:show)
(test-browser:wait-for-applied page)
(monitor-test:wait-for-rates!)

(test "the grid holds one panel a row at 390 px, more as the view widens"
  (test-runner:wait-until
    (lambda () (test-browser:wait-for-applied page) (equal? 7 (js "document.querySelectorAll('.monitor-panel:not([hidden])').length"))))
  (check-equal? 3 (columns-on page))
  (let ([middle (test-browser:open (page-options [width 900] [height 900] [color-scheme (color-scheme light)]))]
        [phone (test-browser:open (page-options [width 390] [height 844] [color-scheme (color-scheme light)]))])
    (test-browser:wait-for-applied middle)
    (test-browser:wait-for-applied phone)
    (check-equal? 2 (columns-on middle))
    (check-equal? 1 (columns-on phone))
    (test-browser:close! middle)
    (test-browser:close! phone)))

(test "every chart of the shown panels draws, and the drawn charts fetched ECharts once"
  (test-runner:wait-until (lambda () (equal? 7 (js "document.querySelectorAll('charts-chart canvas').length"))))
  (check-equal? 1 (js "performance.getEntriesByType('resource').filter((e) => e.name.includes('echarts.esm.min.js')).length")))

(test "a click on a title expands its panel across the grid with taller charts and its details, leaving point; again, back"
  (let ([point (views:point (view))]
        [height (js "document.querySelector('.monitor-panel charts-chart').getBoundingClientRect().height")])
    (test-browser:click! page (toggle "CPU"))
    (test-browser:wait-for-applied page)
    (check (js "document.querySelector('.monitor-panel').hasAttribute('data-expanded')"))
    (check-equal? "true" (js "document.querySelector('.monitor-panel-toggle').getAttribute('aria-expanded')"))
    (check (< (abs (- (js "document.querySelector('.monitor-panel').getBoundingClientRect().width")
                      (js "document.querySelector('.monitor-grid').getBoundingClientRect().width")))
              1))
    (check (< (abs (- (* 2 height) (js "document.querySelector('.monitor-panel charts-chart').getBoundingClientRect().height"))) 1))
    (test-runner:wait-until (lambda () (equal? 8 (js "document.querySelectorAll('charts-chart canvas').length"))))
    (check-equal? point (views:point (view)))
    (test-browser:click! page (toggle "CPU"))
    (test-browser:wait-for-applied page)
    (check (not (js "document.querySelector('.monitor-panel').hasAttribute('data-expanded')")))))

(test "a drag from a title selects nothing and leaves point"
  (let ([point (views:point (view))])
    (test-browser:drag! page (toggle "Memory") (let ([b (test-browser:call (lambda () (element-box (toggle "Network"))))])
                                                 (make-point (+ (rectangle-x b) 2) (+ (rectangle-y b) 2))))
    (test-browser:wait-for-applied page)
    (check-equal? point (views:point (view)))
    (check-equal? #f (views:mark (view)))
    (check-equal? 0 (js "document.querySelectorAll('.monitor-panel[data-expanded]').length"))))

(test "meters and panels take their colours from the tokens, in light and dark"
  (let ([light (js "getComputedStyle(document.querySelector('.monitor-panel')).backgroundColor")])
    (check (string? light))
    (test-browser:call
      (lambda () (cdp-call (page-session page) "Emulation.setEmulatedMedia" '(("features" . #((("name" . "prefers-color-scheme") ("value" . "dark"))))))))
    (test-runner:wait-until (lambda () (not (equal? light (js "getComputedStyle(document.querySelector('.monitor-panel')).backgroundColor")))))
    (test-browser:call
      (lambda () (cdp-call (page-session page) "Emulation.setEmulatedMedia" '(("features" . #((("name" . "prefers-color-scheme") ("value" . "light"))))))))))

(test "under forced colours each meter keeps an outline"
  (test-browser:call
    (lambda () (cdp-call (page-session page) "Emulation.setEmulatedMedia" '(("features" . #((("name" . "forced-colors") ("value" . "active"))))))))
  (check-equal? "solid" (js "getComputedStyle(document.querySelector('meter.monitor-meter')).borderTopStyle"))
  (test-browser:call
    (lambda () (cdp-call (page-session page) "Emulation.setEmulatedMedia" '(("features" . #((("name" . "forced-colors") ("value" . "none")))))))))

(define (server-heap)
  (test-runner:collect-garbage)
  (bytes-allocated))

(test "a dashboard drawn for many readings makes no edit and Tuna's heap stays level"
  (options:set! monitor:interval 0.1)
  (options:set! charts:interval 0.1)
  (let ([b (monitor-test:dashboard)])
    (monitor-test:wait-for-readings 100)
    (test-browser:wait-for-applied page)
    (let ([version (buffers:version b)] [before (server-heap)])
      (monitor-test:wait-for-readings 200)
      (test-browser:wait-for-applied page)
      (check-equal? version (buffers:version b))
      (check (< (- (server-heap) before) 2000000))))
  (options:set! monitor:interval 0.2)
  (options:set! charts:interval 0.2))

(test "a killed *Monitor* a page drew is collected while the page stays open"
  (test-browser:wait-for-applied page)
  (let ([shown (weak-cons (monitor-test:dashboard) '())])
    (buffers:kill! (car shown))
    (test-browser:wait-for-applied page)
    (test-runner:wait-until
      (lambda ()
        (test-runner:collect-garbage)
        (bwp-object? (car shown))))))

(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (monitor) (monitor-test) (charts) (machine) (metrics)
        (buffers) (views) (layout) (options) (design-tokens) (modus) (echo-area))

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
;; The page leads the view once its input moves point, so the dashboard
;; is fitted to it.
(test-browser:press! page "<right>")
(test-browser:wait-for-applied page)
(monitor-test:wait-for-rates!)

(define (panels-drawn-on page)
  (js-on page "[...document.querySelectorAll('.monitor-panel')].map((p) => p.querySelector('.monitor-panel-toggle').textContent)"))

(test "the dashboard fills its view without scrolling, and draws the panels the fit takes for its size"
  (test-runner:wait-until
    (lambda () (test-browser:wait-for-applied page) (> (vector-length (panels-drawn-on page)) 1)))
  (check-equal? (js "Math.round(document.querySelector('.monitor-grid').getBoundingClientRect().height)")
                (js "document.querySelector('.monitor-grid').closest('.view').clientHeight"))
  (check-equal? (js "document.querySelector('.monitor-grid').closest('.view').clientHeight")
                (js "document.querySelector('.monitor-grid').closest('.view').scrollHeight"))
  (check-equal? "CPU" (vector-ref (panels-drawn-on page) 0))
  (check (js "[...document.querySelectorAll('.monitor-panel')].every((p) => p.getBoundingClientRect().height >= 5 * parseFloat(getComputedStyle(p).lineHeight))")))

(test "the page whose input last moved point leads, and every page draws the panels that fit the leading page"
  (let ([small (test-browser:open (page-options [width 800] [height 600] [color-scheme (color-scheme light)]))]
        [count (vector-length (panels-drawn-on page))])
    (test-browser:wait-for-applied small)
    (test-browser:press! small "n")
    (test-runner:wait-until
      (lambda () (test-browser:wait-for-applied small) (< 0 (vector-length (panels-drawn-on small)) count)))
    (test-browser:wait-for-applied page)
    (check-equal? (panels-drawn-on small) (panels-drawn-on page))
    (test-browser:close! small)
    (test-browser:press! page "p")
    (test-runner:wait-until (lambda () (test-browser:wait-for-applied page) (= count (vector-length (panels-drawn-on page)))))))

(test "every chart of the drawn panels draws, and the drawn charts fetched ECharts once"
  (test-runner:wait-until (lambda () (equal? (js "document.querySelectorAll('.monitor-panel').length")
                                             (js "document.querySelectorAll('.monitor-panel charts-chart canvas').length"))))
  (check-equal? 1 (js "performance.getEntriesByType('resource').filter((e) => e.name.includes('echarts.esm.min.js')).length")))

(test "a click on a title fills the dashboard with its panel and details, leaving point; again, the panels come back"
  (let ([point (views:point (view))] [count (vector-length (panels-drawn-on page))])
    (test-browser:click! page (toggle "CPU"))
    (test-browser:wait-for-applied page)
    (check-equal? '#("CPU") (panels-drawn-on page))
    (check (js "document.querySelector('.monitor-panel').hasAttribute('data-expanded')"))
    (check-equal? "true" (js "document.querySelector('.monitor-panel-toggle').getAttribute('aria-expanded')"))
    (check-equal? point (views:point (view)))
    (test-browser:click! page (toggle "CPU"))
    (test-browser:wait-for-applied page)
    (check-equal? count (vector-length (panels-drawn-on page)))))

(test "a drag from a title selects nothing and leaves point"
  (let ([point (views:point (view))])
    (test-browser:drag! page (toggle "Memory") (let ([b (test-browser:call (lambda () (element-box (toggle "CPU"))))])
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

(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (charts) (charts-test) (buffers) (document) (views)
        (layout) (keys) (commands) (editing) (tables) (web) (options) (design-tokens) (modus))

(options:set! charts:interval 0.2)

(define loads
  (charts:chart
    (title "Load")
    (range 0 1)
    (series (lambda () (list (charts:series "" charts-test:load #f))))
    (limits (lambda () '(("crit" . 0.9))))))

(define load-areas
  (charts:chart
    (title "Load")
    (kind stacked-area)
    (range 0 1)
    (series (lambda () (list (charts:series "" charts-test:load #f))))))

(define heats
  (charts:chart
    (title "Heat")
    (series (lambda () (list (charts:series "heat" charts-test:heat '()))))))

(define page (test-browser:open (page-options [width 1000] [height 800] [color-scheme (color-scheme light)])))

(define (js-on page expression)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" expression) (cons "returnByValue" #t) (cons "awaitPromise" #t)))))])
    (cond
      [(assoc "exceptionDetails" answer) => (lambda (e) (error 'js "the page raised" expression (cdr e)))]
      [else (let ([v (assoc "value" (cdr (assoc "result" answer)))]) (and v (cdr v)))])))

(define (js expression) (js-on page expression))

;; Importing the module the component loaded fetches nothing again.
(define (instance-js-on page n expression)
  (js-on page
    (format "(async () => {
       const src = document.querySelector('script[src*=\"/charts.js\"]').src;
       const echarts = await import(new URL('vendor/echarts.esm.min.js', src).href);
       const chart = echarts.getInstanceByDom(document.querySelectorAll('charts-chart .charts-canvas')[~a]);
       return chart === undefined ? null : ~a; })()" n expression)))

(define (instance-js n expression) (instance-js-on page n expression))

(define (echarts-fetches)
  (js "performance.getEntriesByType('resource').filter((e) => e.name.includes('echarts.esm.min.js')).length"))

(define (inputs-sent)
  (js "performance.getEntriesByType('resource').filter((e) => e.name.endsWith('/input')).length"))

(define (chart-hosts) (test-browser:call (lambda () (page-query page "charts-chart"))))

(define (centre e)
  (let ([b (test-browser:call (lambda () (element-box e)))])
    (make-point (+ (rectangle-x b) (/ (rectangle-width b) 2)) (+ (rectangle-y b) (/ (rectangle-height b) 2)))))

(define (hover! at)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (list (cons "type" "mouseMoved") (cons "x" (inexact (point-x at))) (cons "y" (inexact (point-y at))))))))

(define (tooltip-shown? n text)
  (js (format "[...document.querySelectorAll('charts-chart')[~a].querySelectorAll('div')].some((d) => {
                 const s = getComputedStyle(d);
                 return s.zIndex === '9999999' && s.display !== 'none' && s.visibility !== 'hidden' && Number(s.opacity) > 0
                        && d.textContent.includes('~a'); })" n text)))

(test "with no chart drawn, the page fetches no ECharts"
  (test-browser:wait-for-applied page)
  (check-equal? 0 (echarts-fetches)))

(define b (buffers:make "charts" "intro\n"))

(define (append! content) (buffers:insert! b (- (document:length (buffers:document b)) 1) content))

(append! (charts:atom '((group . "g"))))
(append! "\nbetween\n")
(append! (charts:atom '((group . "g"))))
(append! "\n")
(append! (charts:atom '((group . "h"))))
(append! "\n")

(define (atom-positions)
  (let ([doc (buffers:document b)])
    (filter (lambda (p) (let ([t (document:token doc p)]) (and (document:node? t) (document:atom? t))))
            (iota (document:length doc)))))

(define (atom n) (document:token (buffers:document b) (list-ref (atom-positions) n)))

(charts:set-chart! b (atom 0) loads)
(charts:set-chart! b (atom 1) load-areas)
(charts:set-chart! b (atom 2) heats)

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (window group) (call-with-values (lambda () (charts:window v group)) list))

(test "drawn charts fetch ECharts once, and each keeps one instance and its canvas through readings and morphs"
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (equal? 3 (js "document.querySelectorAll('charts-chart canvas').length"))))
  (test-runner:wait-until (lambda () (instance-js 0 "chart.getOption().series[0].data.length > 0")))
  (js "window.chartsCanvases = [...document.querySelectorAll('charts-chart canvas')]; true")
  (let ([points (instance-js 0 "chart.getOption().series[0].data.length")])
    (charts-test:wait-for-readings 5)
    (test-browser:press! page "C-n C-n C-p")
    (test-browser:wait-for-applied page)
    (test-runner:wait-until (lambda () (> (instance-js 0 "chart.getOption().series[0].data.length") points))))
  (check-equal? 3 (js "document.querySelectorAll('charts-chart canvas').length"))
  (check (js "window.chartsCanvases.every((c) => c.isConnected)"))
  (check-equal? 1 (echarts-fetches)))

(test "the pointer over a chart shows each series' value at that time there and in its group's charts, and sends nothing"
  (let ([sent (inputs-sent)])
    (hover! (centre (car (chart-hosts))))
    (test-runner:wait-until (lambda () (and (tooltip-shown? 0 "%") (tooltip-shown? 1 "%"))))
    (check (not (tooltip-shown? 2 "°C")))
    (check-equal? "crosshair" (js "getComputedStyle(document.querySelector('charts-chart canvas')).cursor"))
    (check-equal? "none" (js "getComputedStyle(document.querySelector('charts-chart')).backgroundImage"))
    (check-equal? sent (inputs-sent))
    (for-each
      (lambda (n)
        (check (instance-js n "(() => {
                 const shapes = chart.getZr().storage.getDisplayList(true);
                 const lines = shapes.filter((e) => e.type === 'ec-polyline');
                 const areas = shapes.filter((e) => e.type === 'ec-polygon');
                 return lines.length > 0 && lines.every((e) => e.style.stroke)
                        && areas.every((e) => e.style.fill); })()")))
      '(0 1))
    (check (instance-js 1 "chart.getZr().storage.getDisplayList(true).some((e) => e.type === 'ec-polygon')"))
    (hover! (make-point 5 5))))

(test "every colour ECharts is given is one its parser reads"
  (for-each
    (lambda (n)
      (check (instance-js n "(() => {
               const o = chart.getOption();
               const colours = [...o.color, o.textStyle.color, o.tooltip[0].backgroundColor,
                                o.tooltip[0].borderColor, o.yAxis[0].splitLine.lineStyle.color, o.xAxis[0].axisLine.lineStyle.color];
               return colours.every((c) => typeof c === 'string' && echarts.color.parse(c)); })()")))
    '(0 1 2)))

(define (texts n)
  (instance-js n "chart.getZr().storage.getDisplayList(true)
                    .filter((e) => (e.type === 'tspan' || e.type === 'text') && !e.ignore && !e.invisible && e.style.text)
                    .map((e) => { const r = e.getBoundingRect().clone(); if (e.transform) r.applyTransform(e.transform);
                                  return [e.style.text, r.height]; })"))

(test "a chart draws no legend and no title in its canvas, and two value labels, the least and the most, each one line"
  (for-each
    (lambda (n)
      (let ([drawn (remp (lambda (t) (equal? "crit" (vector-ref t 0))) (vector->list (texts n)))] [size (instance-js n "chart.getOption().textStyle.fontSize")])
        (check (not (exists (lambda (t) (member (vector-ref t 0) '("Load" "Heat" "a" "b" "heat"))) drawn)))
        (check-equal? 2 (length drawn))
        (check (for-all (lambda (t) (<= (vector-ref t 1) (* 2 size))) drawn))
        (check-equal? 0 (instance-js n "(chart.getOption().legend ?? []).length"))))
    '(0 1 2)))

(define (hue-distance-js colours)
  (format "(() => {
     const hue = (c) => { const m = c.match(/[\\d.]+/g).map(Number); const [r, g, b] = m.map((v) => v / 255);
       const max = Math.max(r, g, b), min = Math.min(r, g, b), d = max - min;
       if (d === 0) return null;
       const h = max === r ? ((g - b) / d) % 6 : max === g ? (b - r) / d + 2 : (r - g) / d + 4;
       return (h * 60 + 360) % 360; };
     const o = chart.getOption(); const limit = hue(o.series[0].markLine.lineStyle.color);
     return Math.min(...~a.map((c) => { const h = hue(c); const d = Math.abs(h - limit); return Math.min(d, 360 - d); })); })()"
          colours))

(test "a limit is a solid line in the limit colour with its label above it, and its hue is far from every series' colour"
  (check-equal? "solid" (instance-js 0 "chart.getOption().series[0].markLine.lineStyle.type"))
  (check (exists (lambda (t) (equal? "crit" (vector-ref t 0))) (vector->list (instance-js 0 "chart.getZr().storage.getDisplayList(true).filter((e) => e.type === 'tspan' || e.type === 'text').map((e) => [e.style.text])"))))
  (check (>= (instance-js 0 (hue-distance-js "o.color")) 30)))

(define pressed '())

(commands:define-command (note-press [event (keys:command-event)])
  "Notes the time and series a press on a chart names."
  (let ([posn (keys:event-start event)])
    (set! pressed (list (charts:posn-time posn) (charts:posn-series posn)))))

(test "a press on a chart names the time under the pointer and the nearest series"
  (keys:bind! charts:keymap "<down-mouse-1>" note-press)
  (let ([host (car (chart-hosts))])
    (test-browser:press-button! page host)
    (test-browser:release-button! page)
    (keys:bind! charts:keymap "<down-mouse-1>" keys:ignore)
    (let ([start (instance-js 0 "chart.getOption().xAxis[0].min / 1000")]
          [end (instance-js 0 "chart.getOption().xAxis[0].max / 1000")])
      (check (< start (car pressed) end))
      (check (memv (cadr pressed) '(0 1))))))

(test "a click on a chart selects its view, puts point on its atom and ends the region"
  (views:set-point! v 1)
  (views:set-mark! v 3)
  (test-browser:click! page (caddr (chart-hosts)))
  (check-equal? (list-ref (atom-positions) 2) (views:point v))
  (check-equal? #f (views:mark v))
  (check (eq? v (layout:selected-view))))

(test "a drag across a chart shows the range dragged, then makes its group's window that range, leaving point and the region"
  (views:set-point! v 1)
  (views:set-mark! v #f)
  (let* ([host (car (chart-hosts))] [from (centre host)] [to (make-point (- (point-x from) 300) (point-y from))])
    (test-browser:press-button! page host)
    (test-browser:move-pointer! page (make-point (- (point-x from) 150) (point-y from)))
    (test-browser:move-pointer! page to)
    (test-runner:wait-until (lambda () (js "!document.querySelector('charts-chart .charts-band').hidden")))
    (check (< 295 (js "document.querySelector('charts-chart .charts-band').getBoundingClientRect().width") 305))
    (test-browser:release-button! page)
    (check (js "document.querySelector('charts-chart .charts-band').hidden"))
    (let ([w (window "g")])
      (check (cadr w))
      (check (< 0 (car w) 60)))
    (check-equal? '(60 #f) (window "h"))
    (check-equal? 1 (views:point v))
    (check-equal? #f (views:mark v))
    (test-browser:wait-for-applied page)
    (test-runner:wait-until
      (lambda () (equal? (instance-js 0 "chart.getOption().xAxis[0].min") (instance-js 1 "chart.getOption().xAxis[0].min"))))))

(test "a second tab showing the view shows the same window"
  (let ([other (test-browser:open (page-options [width 1000] [height 800] [color-scheme (color-scheme light)]))])
    (test-runner:wait-until (lambda () (instance-js-on other 0 "true")))
    (test-runner:wait-until
      (lambda () (equal? (instance-js 0 "chart.getOption().xAxis[0].min") (instance-js-on other 0 "chart.getOption().xAxis[0].min"))))
    (test-browser:close! other)))

(test "a double click on a chart makes its window follow now, keeping its length, and selects no word"
  (let ([seconds (car (window "g"))])
    (test-browser:double-click! page (car (chart-hosts)))
    (check-equal? (list seconds #f) (window "g"))
    (check-equal? #f (views:mark v))))

(test "+, - and = on a chart's atom change its group's window"
  (views:set-point! v (list-ref (atom-positions) 0))
  (test-browser:press! page "=")
  (check-equal? '(60 #f) (window "g"))
  (test-browser:press! page "+")
  (check-equal? '(30 #f) (window "g"))
  (test-browser:press! page "=")
  (check-equal? '(60 #f) (window "g")))

(test "a series absent from some readings draws a break there"
  (charts-test:set-loads! '(("a" . 0.25)))
  (charts-test:wait-for-readings 3)
  (charts-test:set-loads! '(("a" . 0.25) ("b" . 0.5)))
  (charts-test:wait-for-readings 3)
  (test-browser:wait-for-applied page)
  (test-runner:wait-until
    (lambda () (instance-js 0 "chart.getOption().series.find((s) => s.name === 'b').data.some((d) => d[1] === null)")))
  (check (not (instance-js 0 "chart.getOption().series.find((s) => s.name === 'a').data.some((d) => d[1] === null)"))))

(define (axis-colour) (instance-js 0 "chart.getOption().textStyle.color"))

(define (token-colour name)
  (js (format "(() => { const p = document.createElement('span'); p.style.color = 'var(~a)';
                       document.querySelector('charts-chart').append(p);
                       const c = document.createElement('canvas').getContext('2d');
                       c.fillStyle = getComputedStyle(p).color; p.remove(); c.fillRect(0, 0, 1, 1);
                       const [r, g, b] = c.getImageData(0, 0, 1, 1).data;
                       return `rgb(${r}, ${g}, ${b})`; })()" name)))

(define (set-scheme! scheme)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        `(("features" . #((("name" . "prefers-color-scheme") ("value" . ,scheme)))))))))

(define (write-config! name text)
  (call-with-output-file (string-append (getenv "HOME") "/.config/tuna/" name) (lambda (p) (put-string p text)) 'replace))

(test "colours follow the system's light or dark setting, a theme's change and an edit of the user's stylesheet"
  (let ([light (axis-colour)])
    (check-equal? (token-colour "--tuna-text-muted") light)
    (set-scheme! "dark")
    (test-runner:wait-until (lambda () (not (equal? light (axis-colour)))))
    (check-equal? (token-colour "--tuna-text-muted") (axis-colour))
    (set-scheme! "light")
    (test-runner:wait-until (lambda () (equal? light (axis-colour)))))
  (write-config! "plain-theme.css" "@layer themes { .charts-atom { --charts-axis-text: rgb(1, 2, 3); } }\n")
  (tables:set! web:stylesheets 'theme "plain-theme.css")
  (test-runner:wait-until (lambda () (equal? "rgb(1, 2, 3)" (axis-colour))))
  (write-config! "user.css" ".charts-atom { --charts-axis-text: rgb(4, 5, 6); }\n")
  (tables:set! web:stylesheets 'user "user.css")
  (test-runner:wait-until (lambda () (equal? "rgb(4, 5, 6)" (axis-colour))))
  (write-config! "user.css" ".charts-atom { --charts-axis-text: rgb(7, 8, 9); }\n")
  (test-runner:wait-until (lambda () (equal? "rgb(7, 8, 9)" (axis-colour)))))

(test "a deleted chart atom's component disposes its instance"
  (js "window.chartsGone = document.querySelectorAll('charts-chart .charts-canvas')[2]; true")
  (let ([p (list-ref (atom-positions) 2)])
    (buffers:replace! b p (+ p 1) ""))
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (equal? 2 (js "document.querySelectorAll('charts-chart').length"))))
  (check (js "!window.chartsGone.isConnected && window.chartsGone.getAttribute('_echarts_instance_') === ''")))

(define (wanted?) (charts-test:wanted-by-charts? charts-test:ticks))

(test "a chart is read only while the browser draws it: not once scrolled out of its lines, shown elsewhere, edited away or killed"
  (let ([long (buffers:make "long" "")] [plain (buffers:make "plain" "")])
    (buffers:insert! long 1 (charts:atom '()))
    (buffers:insert! long 2 (apply string-append "\n" (make-list 2000 "line\n")))
    (charts:set-chart! long (document:token (buffers:document long) 1) loads)
    (layout:switch-to-buffer long)
    (test-browser:wait-for-applied page)
    (test-runner:wait-until wanted?)
    (let ([view-box (test-browser:call (lambda () (element-box (car (page-query page (format "#view-~a" (views:id v)))))))])
      (test-browser:call
        (lambda () (page-wheel! page (make-point (+ (rectangle-x view-box) 200) (+ (rectangle-y view-box) 200)) 0 20000))))
    (test-runner:wait-until (lambda () (not (wanted?))))
    (views:scroll-to! v 1 (views:align top))
    (test-browser:wait-for-applied page)
    (test-runner:wait-until wanted?)
    (layout:switch-to-buffer plain)
    (test-browser:wait-for-applied page)
    (test-runner:wait-until (lambda () (not (wanted?))))
    (layout:switch-to-buffer long)
    (test-browser:wait-for-applied page)
    (test-runner:wait-until wanted?)
    (buffers:replace! long 1 2 "")
    (check (not (wanted?)))
    (buffers:insert! long 1 (charts:atom '()))
    (charts:set-chart! long (document:token (buffers:document long) 1) loads)
    (test-browser:wait-for-applied page)
    (test-runner:wait-until wanted?)
    (buffers:kill! long)
    (check (not (wanted?)))))

(define quiet
  (charts:chart
    (title "Quiet")
    (series (lambda () (list (charts:series "nothing yet" charts-test:load '("absent")))))))

(test "a chart whose series have no points names them and says No data"
  (let ([q (buffers:make "quiet" "")])
    (buffers:insert! q 1 (charts:atom '()))
    (charts:set-chart! q (document:token (buffers:document q) 1) quiet)
    (layout:switch-to-buffer q)
    (test-browser:wait-for-applied page)
    (test-runner:wait-until (lambda () (instance-js 0 "true")))
    (check-equal? "No data" (js "(() => { const e = document.querySelector('charts-chart .charts-empty'); return e.hidden ? null : e.textContent; })()"))
    (check-equal? '#("nothing yet") (instance-js 0 "chart.getOption().series.map((s) => s.name)"))))

(test "under forced colours each series of a chart has its own dash"
  (charts:show-metric charts-test:load '("a"))
  (charts:set-chart! (views:buffer (layout:selected-view)) (document:token (buffers:document (views:buffer (layout:selected-view))) 1) loads)
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (instance-js 0 "chart.getOption().series.length >= 2")))
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia" '(("features" . #((("name" . "forced-colors") ("value" . "active"))))))))
  (test-runner:wait-until
    (lambda () (equal? '#("solid" "dashed") (instance-js 0 "chart.getOption().series.slice(0, 2).map((s) => s.lineStyle?.type)")))))

(define (lines-high)
  (js "(() => { const host = document.querySelector('charts-chart');
                const line = parseFloat(getComputedStyle(host.closest('.view')).getPropertyValue('--views-line-height'));
                return host.getBoundingClientRect().height / line; })()"))

(test "a chart is eight of its view's lines high, and its text and height follow the view's text scale"
  (let ([v (layout:selected-view)] [size (lambda () (instance-js 0 "chart.getOption().textStyle.fontSize"))])
    (test-runner:wait-until (lambda () (number? (size))))
    (check (< (abs (- (lines-high) 8)) 0.05))
    (let ([before (size)])
      (check-equal? before (js "parseFloat(getComputedStyle(document.querySelector('charts-chart')).fontSize)"))
      (views:with-view v (views:text-scale-increase 2))
      (test-browser:wait-for-applied page)
      (test-runner:wait-until (lambda () (> (size) before)))
      (check (< (abs (- (lines-high) 8)) 0.05)))))

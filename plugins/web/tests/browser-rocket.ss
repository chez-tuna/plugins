(import (tuna) (test) (test-runner) (test-browser) (cdp page) (web) (haml) (tables) (layout) (buffers) (document))

(define (home-file path) (string-append (getenv "HOME") "/.config/tuna/" path))

(call-with-output-file (home-file "probe.js")
  (lambda (p)
    (put-string p "import { rocket } from \"datastar\";\n")
    (put-string p "rocket(\"web-probe\", {\n")
    (put-string p "  mode: \"light\", ignoredByMorph: \"children\", renderOnPropChange: false,\n")
    (put-string p "  props: ({ string }) => ({ label: string.default(\"\") }),\n")
    (put-string p "  render: ({ html }) => html`<span class=\"web-probe-shown\"></span>`,\n")
    (put-string p "  onFirstRender: ({ host, props, observeProps }) => {\n")
    (put-string p "    const shown = host.querySelector(\".web-probe-shown\");\n")
    (put-string p "    const show = () => { shown.textContent = props.label; };\n")
    (put-string p "    show();\n")
    (put-string p "    observeProps(show, \"label\");\n")
    (put-string p "  },\n")
    (put-string p "});\n"))
  'replace)

(tables:set! web:scripts 'probe "probe.js")

(define label "first")

(define (draw-probe node view)
  (haml (:web-probe ([id "web-probe-1"] ["label" label]))))

(buffers:define-kind probe (content atom) (draw draw-probe))

(define b (buffers:make (buffers:free-name "probe") ""))

(buffers:insert! b 1 (probe '()))

(layout:switch-to-buffer b)

(define page (test-browser:open (page-options [width 800] [height 500] [color-scheme (color-scheme light)])))

(define (shown-text)
  (let ([found (test-browser:call (lambda () (page-query page "web-probe .web-probe-shown")))])
    (and (pair? found) (test-browser:call (lambda () (element-text (car found)))))))

(test "a module in web:scripts defines a Rocket component, which upgrades the host the server draws and follows its attribute through morphs"
  (test-runner:wait-until (lambda () (equal? "first" (shown-text))))
  (set! label "second")
  (buffers:insert! b 2 "x")
  (test-browser:wait-for-applied page)
  (test-runner:wait-until (lambda () (equal? "second" (shown-text))))
  (check-equal? 1 (length (test-browser:call (lambda () (page-query page "web-probe .web-probe-shown"))))))

(import (tuna) (test) (test-runner) (test-browser) (cdp page) (web) (haml) (tables) (layout) (views) (buffers) (keys)
        (commands))

(define (home-file path) (string-append (getenv "HOME") "/.config/tuna/" path))

(call-with-output-file (home-file "part-probe.js")
  (lambda (p)
    (put-string p "document.addEventListener(\"tuna-part\", (event) => {\n")
    (put-string p "  if (event.target.closest(\".views-part-probe\") !== null)\n")
    (put-string p "    event.detail.part = { x: Math.round(event.detail.x), y: Math.round(event.detail.y) };\n")
    (put-string p "});\n"))
  'replace)

(tables:set! web:scripts 'part-probe "part-probe.js")

(define parts '())

(define (note! part) (set! parts (cons part parts)))

(commands:define-command (note-press [event (keys:command-event)])
  "Notes the part a press names."
  (note! (list 'press (views:posn-part (keys:event-start event)))))

(commands:define-command (note-click [event (keys:command-event)])
  "Notes the part a click names."
  (note! (list 'click (views:posn-part (keys:event-start event)))))

(commands:define-command (note-drag [event (keys:command-event)])
  "Notes the parts a drag names at its start and end."
  (note! (list 'drag (views:posn-part (keys:event-start event)) (views:posn-part (keys:event-end event)))))

(tables:define-table probe-keys "Presses on the probe.")

(keys:bind! probe-keys "<down-mouse-1>" note-press)
(keys:bind! probe-keys "<mouse-1>" note-click)
(keys:bind! probe-keys "<drag-mouse-1>" note-drag)

(define (draw-probe node view)
  (haml (:div.views-part-probe ([data-keymap (views:keymap-mark probe-keys)] [data-part "named"]
                                [style "inline-size: 200px; block-size: 100px"]))))

(buffers:define-kind probe (content atom) (draw draw-probe))

(define b (buffers:make (buffers:free-name "parts") ""))

(buffers:insert! b 1 (probe '()))

(layout:switch-to-buffer b)

(define page (test-browser:open (page-options [width 800] [height 500] [color-scheme (color-scheme light)])))

(define (probe-element) (car (test-browser:call (lambda () (page-query page ".views-part-probe")))))

(define (field part name) (cdr (assoc name part)))

(test "a part page code names for the press comes before the attribute's, and reads as an input item's value"
  (set! parts '())
  (test-browser:click! page (probe-element))
  (let ([press (cadr (assq 'press parts))] [click (cadr (assq 'click parts))])
    (check-equal? 100 (field press "x"))
    (check-equal? 50 (field press "y"))
    (check-equal? press click)))

(test "the release of a drag asks the element that answered the press again, with its own place, outside the element too"
  (set! parts '())
  (let* ([box (test-browser:call (lambda () (element-box (probe-element))))]
         [to (make-point (+ (rectangle-x box) 350) (+ (rectangle-y box) 50))])
    (test-browser:drag! page (probe-element) to)
    (let ([drag (assq 'drag parts)])
      (check drag)
      (check-equal? 100 (field (cadr drag) "x"))
      (check-equal? 350 (field (caddr drag) "x")))))

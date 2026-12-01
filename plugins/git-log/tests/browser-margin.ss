(import (tuna) (test) (test-browser) (cdp) (cdp page) (design-tokens) (options) (buffers) (views) (layout) (ui) (git) (git-mode)
        (git-diff) (git-status) (git-log) (git-log-test) (git-status-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define repo (git-log-test:repository! "repo" 3))

(define long-summary
  "A summary long enough to reach the margin of a narrow view, so the row must give room to the author and the date")

;; A merge whose two sides each have a long summary, so a lane passes
;; beside each long row; made without a checkout, as the working tree has
;; changes.
(define (commit! message . parents)
  (let ([out (apply git-status-test:git-out "repo" "commit-tree" "HEAD^{tree}" "-m" message
                    (apply append (map (lambda (p) (list "-p" p)) parents)))])
    (substring out 0 (fx- (string-length out) 1))))

(let* ([head (let ([out (git-status-test:git-out "repo" "rev-parse" "HEAD")]) (substring out 0 (fx- (string-length out) 1)))]
       [side (commit! (string-append "Side: " long-summary) head)]
       [main (commit! (string-append "Main: " long-summary) head)])
  (git! "repo" "update-ref" "refs/heads/main" (commit! "Merge side" main side)))

(define wide (test-browser:open (page-options [width 1400] [height 600] [color-scheme (color-scheme light)])))

(define narrow (test-browser:open (page-options [width 600] [height 600] [color-scheme (color-scheme light)])))

(define (boxes page selector)
  (test-browser:call (lambda () (map element-box (page-query page selector)))))

(define (box page selector) (car (boxes page selector)))

(define (right r) (+ (rectangle-x r) (rectangle-width r)))

(define (bottom r) (+ (rectangle-y r) (rectangle-height r)))

(define (near? a b) (< (abs (- a b)) 1.5))

(define (applied!)
  (test-browser:wait-for-applied wide)
  (test-browser:wait-for-applied narrow))

(define row-margin ".ui-section[data-type=\"commit\"] .git-mode-margin")

(define row-line ".ui-section[data-type=\"commit\"] .ui-section-heading > .line")

(define row-graph ".ui-section[data-type=\"commit\"] .commit-graph-row")

(define (margin-on-top? page r)
  (let ([x (+ (rectangle-x r) (* 0.6 (rectangle-width r)))] [y (+ (rectangle-y r) (* 0.5 (rectangle-height r)))])
    (test-browser:call
      (lambda ()
        (cdr (assoc "value"
                    (cdr (assoc "result"
                                (cdp-call (page-session page) "Runtime.evaluate"
                                  (list (cons "expression"
                                              (format "document.elementFromPoint(~a, ~a).closest('.git-mode-margin') !== null" x y))
                                        (cons "returnByValue" #t)))))))))))

;; Each commit row one line high with its graph's height, each row's
;; graph meeting the next row's, and each margin on top of whatever text
;; runs under it.
(define (check-rows! page)
  (let ([lines (boxes page row-line)] [graphs (boxes page row-graph)] [margins (boxes page row-margin)])
    (check (pair? graphs))
    (check-equal? (length lines) (length graphs))
    (for-each (lambda (l g) (check (near? (rectangle-height l) (rectangle-height g)))) lines graphs)
    (let loop ([gs graphs])
      (when (and (pair? gs) (pair? (cdr gs)))
        (check (near? (bottom (car gs)) (rectangle-y (cadr gs))))
        (loop (cdr gs))))
    (for-each (lambda (m l) (check (near? (right m) (right l))) (check (margin-on-top? page m))) margins lines)))

(define (style page selector property)
  (test-browser:call (lambda () (element-style (car (page-query page selector)) property))))

(define (check-margin-width!)
  (check (near? (rectangle-width (box wide row-margin)) (rectangle-width (box narrow row-margin)))))

(git-status-test:press! "l l")
(applied!)

(test "a Git buffer does not wrap its lines, whatever views:wrap-lines is globally"
  (check-equal? #f (buffers:with-buffer (views:buffer (git-status-test:view)) (views:wrap-lines)))
  (check-equal? #f (buffers:with-buffer (git-status-test:status-buffer) (views:wrap-lines))))

(test "with lines wrapping by default, a log's commit rows are one line each in a narrow view, the lanes unbroken and the margin over a long summary"
  (check-rows! narrow)
  (check-rows! wide)
  (check-margin-width!))

(test "a margin's background is its row's: the current section's highlight, or the view's"
  (git-status-test:press! "n")
  (applied!)
  (check-equal? (style narrow ".ui-section.current" "background-color")
                (style narrow ".ui-section.current[data-type=\"commit\"] .git-mode-margin" "background-color"))
  (check-equal? (style narrow ".layout-region" "background-color")
                (style narrow ".ui-section[data-type=\"commit\"]:not(.current) .git-mode-margin" "background-color")))

(test "with lines not wrapping, a log's commit rows are one line each in a narrow view, the lanes unbroken and the margin over a long summary"
  (options:set! views:wrap-lines #f)
  (applied!)
  (check-rows! narrow)
  (check-rows! wide)
  (check-margin-width!)
  (options:unset! views:wrap-lines)
  (applied!))

(test "the status buffer's commit lists, with their graph and margin, keep one line per commit in a narrow view"
  (git-status-test:press! "q")
  (git-status-test:press! "L - g g")
  (git-status-test:press! "L L")
  (git-status-test:go-to-section! '(unpushed . "@{upstream}"))
  (views:scroll-to! (git-status-test:view) (views:point (git-status-test:view)) (views:align top))
  (applied!)
  (check-rows! narrow))

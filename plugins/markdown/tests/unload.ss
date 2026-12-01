(import (tuna) (test) (test-user) (buffers) (document) (views) (layout) (web) (tables) (markdown) (markdown-test page))

(define (view) (layout:selected-view))

(define (shown class) (test-user:elements (test-user:screen) class))

(define (browsed) (map cdr (filter (lambda (call) (equal? "browse-url" (car call))) (test-user:take-page-calls!))))

(define b (markdown-test/page:make "*page*" "# Title\n\nRead [the guide](https://tuna.example/guide).\n"))

(views:set-buffer! (view) b)

(define old (module-owner '(markdown)))

(test "unloading markdown takes back its kinds, keys and stylesheet: its buffers keep their text, drawn as plain lines, and a click on a link follows nothing"
  (test-user:settle)
  (check-equal? '("Title") (map test-user:element-text (shown "markdown-heading")))
  (test-user:take-page-calls!)
  (test-user:click! (view) 18)
  (check-equal? '("https://tuna.example/guide") (browsed))
  (unload-owner! old)
  (test-user:settle)
  (check-equal? '(() #f) (list (shown "markdown-heading") (tables:ref web:stylesheets 'markdown #f)))
  (check-equal? '("Title" "Read the guide.") (map test-user:element-text (shown "line")))
  (check-equal? "Title\nRead the guide.\n" (document:text (buffers:document b)))
  (test-user:click! (view) 18)
  (check-equal? '() (browsed)))

;; A form's names are found when the form is evaluated, so the module
;; loads again before the form that uses it.
(load-module! '(markdown))

(test "a new instance draws the buffers' nodes again, and its links follow"
  (test-user:settle)
  (check-equal? '("Title") (map test-user:element-text (shown "markdown-heading")))
  (test-user:click! (view) 18)
  (check-equal? '("https://tuna.example/guide") (browsed)))

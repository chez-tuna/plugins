(import (tuna) (test) (test-runner) (test-user) (commands) (keys) (transient) (transient-test))

(define rebase #f)

(define pull-rebase #f)

(define asked '())

(define (set-rebase! value) (set! rebase value))

(define (read-choice question choices)
  (set! asked (cons (cons question choices) asked))
  (car (last-pair choices)))

(transient:define-menu m "A menu of settings.")

(commands:define-command (show-m) "Shows m." (transient:show! m))

(keys:bind! keys:global "C-c v" show-m)

(transient:add! m "Configure main"
  (transient:variable "r" "branch.main.rebase" (lambda () rebase) '("true" "false") set-rebase! read-choice
                      (lambda () (if pull-rebase (string-append "pull.rebase:" pull-rebase) "default:false"))))

;; Each part of the entry's choices as drawn: its text and how it is
;; drawn, value, inactive or warning.
(define (choices)
  (let ([shown (test-user:elements (test-user:screen) "transient-choices")])
    (and (pair? shown)
         (map (lambda (part)
                (list (test-user:element-text part)
                      (cond
                        [(test-user:element-attribute part "data-face")
                         => (lambda (face) (if (string=? face "warning") 'warning 'inactive))]
                        [else 'value])))
              (filter (lambda (child)
                        (and (pair? child) (symbol? (car child)) (not (eq? (car child) '\x40;))
                             (member (test-user:element-attribute child "class") '("transient-value" "transient-inactive"))))
                      (cdr (car shown)))))))

(define (choices-text) (test-user:element-text (car (test-user:elements (test-user:screen) "transient-choices"))))

(test-user:show! "|one\n")

(test "a variable draws its description, then its choices and the fallback in brackets, the fallback in effect while none is set"
  (test-user:press! "C-c v")
  (check-equal? '("Configure main" ("r" "branch.main.rebase")) (car (transient-test:menu)))
  (check-equal? "[true|false|default:false]" (choices-text))
  (check-equal? '(("true" inactive) ("false" inactive) ("default:false" value)) (choices)))

(test "its key sets the next choice, after the last it unsets the value, and the menu stays open, redrawn"
  (test-user:press! "r")
  (check-equal? '("true" (("true" value) ("false" inactive) ("default:false" inactive))) (list rebase (choices)))
  (test-user:press! "r")
  (check-equal? '("false" (("true" inactive) ("false" value) ("default:false" inactive))) (list rebase (choices)))
  (test-user:press! "r")
  (check-equal? '(#f (("true" inactive) ("false" inactive) ("default:false" value))) (list rebase (choices))))

(test "a value that is no choice is drawn first, as a warning, and its key unsets it"
  (set! rebase "merges")
  (set! pull-rebase "true")
  (test-user:settle)
  (check-equal? "[merges|true|false|pull.rebase:true]" (choices-text))
  (check-equal? '(("merges" warning) ("true" inactive) ("false" inactive) ("pull.rebase:true" inactive)) (choices))
  (test-user:press! "r")
  (check-equal? #f rebase))

(test "C-u and its key read the value with the caller's reader, among the choices and (unset); (unset) unsets it"
  (set! rebase "true")
  (test-user:press! "C-u r")
  (check-equal? '(("branch.main.rebase: " "true" "false" "(unset)")) asked)
  (check-equal? #f rebase)
  (check (transient-test:menu))
  (test-user:press! "C-g"))

(test "its arguments are checked"
  (check-raises (test-runner:raised-with 'transient:variable "not a procedure")
    (transient:variable "r" "x" #f '() set-rebase! read-choice))
  (check-raises (test-runner:raised-with 'transient:variable "neither a list of strings nor a procedure")
    (transient:variable "r" "x" (lambda () #f) '(true) set-rebase! read-choice))
  (check-raises (test-runner:raised-with 'transient:variable "neither a procedure nor #f")
    (transient:variable "r" "x" (lambda () #f) '() set-rebase! read-choice "default")))

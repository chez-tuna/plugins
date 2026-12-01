(import (tuna) (test) (modes) (prog) (buffers) (hooks) (options) (tables) (buffers-test)
        (modes-test text) (modes-test fill) (modes-test code))

(define (local option b) (buffers:with-buffer b (option)))

(options:define-option probe 0 fixnum? "A value set by hand.")

(define (state b) (list (modes:major-mode b) (local modes-test/fill:column b) (local probe b)))

(define code (buffers:make "code" "f(x)\n"))
(define notes (buffers:make "notes" "Buy milk.\n"))
(define plain (buffers:make "plain" "x"))

(modes:set-major-mode modes-test/code:mode code)
(modes:set-major-mode modes-test/text:mode notes)
(buffers:with-buffer code (options:set-local! probe 33))

(import (modes-test indent))

(test "a plugin loaded after buffers are open reaches those in its modes with its hook entries, and no other"
  (check-equal? '(2 8 8) (map (lambda (b) (local modes-test/indent:width b)) (list code notes plain))))


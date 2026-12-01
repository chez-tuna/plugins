(import (tuna) (test) (test-runner) (test-user) (plugins) (files) (buffers) (layout) (layout-split) (editing) (echo-area)
        (eval) (eval-test))

(eval-test:write-greet!)
(eval-test:write-file! ".config/tuna/lib/greeter.sls" "#!tuna\n(import (greet))\n(define (text) (greet:text \"Harpo\"))\n")

(define init-path ".config/tuna/init.ss")

(eval-test:write-file! init-path
  (format "~s\n~s\n~s\n"
    '(import (tuna) (plugins) (hooks) (files) (greeter))
    '(define generation 1)
    '(hooks:add! files:after-save (lambda (buffer) (plugins:reload!)))))

(plugins:load-configuration!)

(define (defined name) (guard (c [(not (cancelled? c)) #f]) (eval:eval-text name)))

(test "with one line in init.ss, C-x C-s in a module's file reloads the module"
  (let ([greet (eval-test:show! (files:visit (eval-test:home-path ".config/tuna/lib/greet.sls")))])
    (eval-test:next-file-tick)
    (buffers:insert! greet (eval-test:position-of greet "(define" 0) "(define (other) 'saved)\n")
    (test-user:press! "C-x C-s")
    (test-runner:wait-until (lambda () (defined "(greet:other)")))
    (check-equal? (list 'saved "Hello, Harpo!") (list (eval:eval-text "(greet:other)") (greeter:text)))))

(test "and C-x C-s in init.ss reads the configuration again, which stays live"
  (let ([init (eval-test:show! (files:visit (eval-test:home-path init-path)))]
        [before (plugins:configuration-owner)])
    (eval-test:next-file-tick)
    (buffers:insert! init (eval-test:position-of init "(hooks:add!" 0) "(define generation 2)\n")
    (test-user:press! "C-x C-s")
    (test-runner:wait-until (lambda () (equal? 2 (defined "generation"))))
    (check (not (eq? before (plugins:configuration-owner))))
    (check (owner-live? (plugins:configuration-owner)))))

(import (tuna) (test) (eval-test caught-reports) (test-user) (keys) (commands) (files) (buffers) (layout) (layout-split) (editing)
        (echo-area) (plugins) (eval) (eval-test))

(define (reload-says)
  (let* ([shown #f]
         [reports (eval-test:reports-during
                    (lambda () (set! shown (eval-test:after-message (lambda () (commands:run eval:reload))))))])
    (list shown reports)))

(eval-test:write-greet!)
(eval-test:write-file! ".config/tuna/lib/greeter.sls" "#!tuna\n(import (greet))\n(define (text) (greet:text \"Harpo\"))\n")
(eval-test:write-file! ".config/tuna/lib/counter.sls"
  "(library (counter) (export bump!) (import (chezscheme)) (define n 0) (define (bump!) (set! n (+ n 1)) n))\n")
(eval-test:write-file! ".config/tuna/lib/counting.sls" "#!tuna\n(import (counter))\n(define (count!) (bump!))\n")

(import (greeter) (counting))

(test "M-x eval:reload with nothing changed on disk says Nothing changed"
  (check-equal? '("Nothing changed" ()) (reload-says)))

(test "a module whose file changed reloads with its importers, and the message names it"
  (eval-test:write-file! ".config/tuna/lib/greet.sls" "#!tuna\n(define (text n) (string-append \"Howdy, \" n))\n")
  (check-equal? '("Reloaded (greet)" ()) (reload-says))
  (check-equal? "Howdy, Harpo" (greeter:text)))

(keys:bind! keys:global "C-c R" eval:reload)

(test "a modified buffer of a loaded module's file or of init.ss is offered for saving first, and y saves it before the reload"
  (eval-test:write-file! "notes.txt" "notes\n")
  (eval-test:write-file! ".config/tuna/init.ss" "(define unsaved #f)\n(define kept #t)\n")
  (let ([greet (eval-test:show! (files:visit (eval-test:home-path ".config/tuna/lib/greet.sls")))]
        [init (files:visit (eval-test:home-path ".config/tuna/init.ss"))]
        [notes (files:visit (eval-test:home-path "notes.txt"))])
    (buffers:insert! notes (eval-test:position-of notes "notes" 2) "more")
    (buffers:insert! init (eval-test:position-of init "(define kept" 0) "(define saved #t)\n")
    (eval-test:next-file-tick)
    (buffers:insert! greet (eval-test:position-of greet "(define" 0) "(define (asked) 'yes)\n")
    (test-user:press! "C-c R")
    (check-equal? '("Save file ~/.config/tuna/init.ss? (y or n) y" "Wrote ~/.config/tuna/init.ss")
      (eval-test:logged-after 2 (lambda () (test-user:press! "y"))))
    (check-equal? '("Save file ~/.config/tuna/lib/greet.sls? (y or n) y" "Wrote ~/.config/tuna/lib/greet.sls" "Reloaded (greet) and init.ss")
      (eval-test:logged-after 3 (lambda () (test-user:press! "y"))))
    (check-equal? (list #f #f #t 'yes #t)
      (list (buffers:modified? greet) (buffers:modified? init) (buffers:modified? notes)
            (eval:eval-text "(greet:asked)") (eval:eval-text "saved")))))

(test "a changed configuration is read again and named by its file, after the modules"
  (eval-test:write-file! ".config/tuna/init.ss" "(define read-again 'yes)\n")
  (eval-test:write-file! ".config/tuna/lib/greet.sls" "#!tuna\n(define (text n) (string-append \"Hi, \" n))\n")
  (eval-test:write-file! ".config/tuna/lib/counting.sls" "#!tuna\n(import (counter))\n(define (count!) (* 10 (bump!)))\n")
  (check-equal? '("Reloaded (counting), (greet) and init.ss" ()) (reload-says))
  (check-equal? (list "Hi, Harpo" 'yes) (list (greeter:text) (eval:eval-text "read-again"))))

(test "a plain library whose file changed is named for a restart"
  (check-equal? 10 (counting:count!))
  (eval-test:write-file! ".config/tuna/lib/counter.sls"
    "(library (counter) (export bump!) (import (chezscheme)) (define n 0) (define (bump!) (set! n (+ n 2)) n))\n")
  (check-equal? '("Restart Tuna to load (counter)" ()) (reload-says))
  (eval-test:write-file! ".config/tuna/lib/counting.sls" "#!tuna\n(import (counter))\n(define (count!) (bump!))\n")
  (check-equal? '("Reloaded (counting); restart Tuna to load (counter)" ()) (reload-says))
  (check-equal? 2 (counting:count!)))

(test "a reload that fails is reported, the previous code runs, and no Reloaded line shows"
  (eval-test:write-file! ".config/tuna/lib/greet.sls" "#!tuna\n(define (text n) n)\n(define)\n")
  (check-equal? "invalid syntax" (car (reload-says)))
  (check-equal? "Hi, Harpo" (greeter:text)))

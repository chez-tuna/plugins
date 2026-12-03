(import (tuna) (test) (test-runner) (test-user) (tables) (options) (buffers) (views) (layout) (layout-split) (processes) (runs) (next-error)
        (compilation-errors) (compilation-errors-test))

(define T compilation-errors-test:take-said!)

(mkdir (compilation-errors-test:home-path "proj"))
(mkdir (compilation-errors-test:home-path "proj/sub"))
(compilation-errors-test:write-file! "proj/a.c" "int a;\nint b = c;\nint d;\n")
(compilation-errors-test:write-file! "proj/sub/b.c" "1\n2\n3\nfour\n")
(compilation-errors-test:write-file! "proj/c.py" "x = 1\ny = 2\nz = w\n")

(define build
  (compilation-errors-test:build! "*errors*"
    '("make: Entering"
      "a.c:2:9: error: c undeclared"
      "sub/b.c:4: warning: four"
      "a.c:1:5: note: declared here"
      "built at 12:30:45 today"
      "Traceback (most recent call last):"
      "  File \"c.py\", line 3, in <module>")))

(layout:switch-to-buffer build)

(define bv (layout:selected-view))

(define line-at compilation-errors-test:line-at)

(define visited compilation-errors-test:visited)

;; A move's message and the file it shows each come once its job has
;; read the file, in either order.
(define (said-after keys)
  (test-user:press! keys)
  (let ([said '()])
    (test-runner:wait-until (lambda () (set! said (append said (T))) (pair? said)))
    said))

(test "M-n and TAB go from error to error without visiting, passing over infos; M-p and <backtab> go back; a time stamp and plain lines are no errors"
  (views:set-point! bv 1)
  (test-user:press! "M-n")
  (check-equal? "a.c:2:9: error: c undeclared" (line-at bv))
  (test-user:press! "TAB")
  (check-equal? "sub/b.c:4: warning: four" (line-at bv))
  (test-user:press! "M-n")
  (check-equal? "  File \"c.py\", line 3, in <module>" (line-at bv))
  (check-equal? '((compilation-errors:next-error "Past last error")) (test-runner:shown-reports-during (lambda () (test-user:press! "M-n"))))
  (test-user:press! "M-p")
  (check-equal? "sub/b.c:4: warning: four" (line-at bv))
  (test-user:press! "<backtab>")
  (check-equal? "a.c:2:9: error: c undeclared" (line-at bv))
  (check-equal? '(bv) (list (if (eq? (layout:selected-view) bv) 'bv 'other)))
  (check-equal? '((compilation-errors:previous-error "Moved back before first error"))
                (test-runner:shown-reports-during (lambda () (test-user:press! "M-p")))))

(test "the file name of each error is drawn in error, warning or success by its severity"
  (check-equal? '(("error" "a.c") ("warning" "sub/b.c") ("success" "a.c") ("error" "c.py"))
                (filter (lambda (f) (member (cadr f) '("a.c" "sub/b.c" "c.py"))) (compilation-errors-test:faced bv))))

(test "RET visits the error's file, relative to the run's folder, at its line and column, in another view it selects; the build keeps its view"
  (views:set-point! bv (compilation-errors-test:find-text build "a.c:2"))
  (test-user:press! "RET")
  (check-equal? '("a.c" 2 8) (visited '("a.c" 2 8)))
  (check (memq bv (layout:views)))
  (check-equal? '("Current locus from *errors*") (T))
  (layout:select! bv)
  (views:set-point! bv (compilation-errors-test:find-text build "sub/b.c"))
  (test-user:press! "C-c C-c")
  (check-equal? '("b.c" 4 0) (visited '("b.c" 4 0)))
  (layout:select! bv)
  (views:set-point! bv (compilation-errors-test:find-text build "c.py"))
  (test-user:press! "RET")
  (check-equal? '("c.py" 3 0) (visited '("c.py" 3 0)))
  (T))

(test "C-o shows the error and keeps the build selected; n and p move and show, naming the list"
  (layout:select! bv)
  (views:set-point! bv (compilation-errors-test:find-text build "a.c:2"))
  (test-user:press! "C-o")
  (check-equal? #t (eq? bv (layout:selected-view)))
  (test-runner:wait-until
    (lambda () (exists (lambda (v) (and (equal? "a.c" (buffers:name (views:buffer v))) (= 2 (cadr (compilation-errors-test:place v)))))
                       (layout:views))))
  (let ([said (said-after "n")])
    (check-equal? (list #t "sub/b.c:4: warning: four" '("Next locus from *errors*"))
                  (list (eq? bv (layout:selected-view)) (line-at bv) said)))
  (test-runner:wait-until
    (lambda () (exists (lambda (v) (and (equal? "b.c" (buffers:name (views:buffer v))) (= 4 (cadr (compilation-errors-test:place v)))))
                       (layout:views))))
  (let ([said (said-after "p")])
    (check-equal? (list "a.c:2:9: error: c undeclared" '("Previous locus from *errors*")) (list (line-at bv) said))))

(test "a click on an error, with the first or the middle button, visits it"
  (layout:select! bv)
  (test-user:settle)
  (test-user:click! bv (+ 2 (compilation-errors-test:find-text build "sub/b.c")))
  (check-equal? '("b.c" 4 0) (visited '("b.c" 4 0)))
  (layout:select! bv)
  (test-user:settle)
  (test-user:click! bv (+ 2 (compilation-errors-test:find-text build "a.c:2")) "<mouse-2>")
  (check-equal? '("a.c" 2 8) (visited '("a.c" 2 8)))
  (T))

(test "RET where there is no error says so"
  (layout:select! bv)
  (views:set-point! bv (compilation-errors-test:find-text build "built at"))
  (check-equal? '((compilation-errors:goto-error "No error here")) (test-runner:shown-reports-during (lambda () (test-user:press! "RET")))))

(test "a line cut between two pieces of output is read as one line"
  (let ([b (runs:start "*pieces*" "printf 'a.c:'; sleep 0.3; printf '3:1: error: late\\n'" (processes:options [directory "~/proj"])
             compilation-errors:mode)])
    (test-runner:wait-until (lambda () (runs:status b)))
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) 1)
    (test-user:press! "M-n RET")
    (check-equal? '("a.c" 3 0) (visited '("a.c" 3 0)))
    (T)))

(test "a pattern added to compilation-errors:patterns reads the next run; one with a lower order goes before gnu and takes the text"
  (define err (compilation-errors:make-pattern "^ERR ([^ ]+) ([0-9]+)$" 1 2 #f (compilation-errors:severity warning)))
  (define first-a (compilation-errors:make-pattern "^(a)[.]c:([0-9]+):" 1 2 #f (compilation-errors:severity error)))
  (tables:set! compilation-errors:patterns err 50)
  (tables:set! compilation-errors:patterns first-a 0)
  (let ([b (compilation-errors-test:build! "*mine*" '("ERR a.c 2" "a.c:3:1: error: mine"))])
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) 1)
    (test-user:press! "M-n RET")
    (check-equal? '("a.c" 2 0) (visited '("a.c" 2 0)))
    (layout:switch-to-buffer b)
    (test-user:press! "M-n")
    (check-equal? '("error" "a") (assoc "error" (compilation-errors-test:faced (layout:selected-view))))
    (tables:remove! compilation-errors:patterns err)
    (tables:remove! compilation-errors:patterns first-a)
    (T)))

(test "a pattern whose order is no real number is reported when output is read"
  (let ([late (compilation-errors:make-pattern "^x" 1 1 #f (compilation-errors:severity error))])
    (tables:set! compilation-errors:patterns late 'late)
    (check (exists (lambda (c) (and (who-condition? c) (eq? (condition-who c) 'compilation-errors:patterns)))
                   (test-runner:reports-during (lambda () (compilation-errors-test:build! "*late*" '("x"))))))
    (tables:remove! compilation-errors:patterns late)))

(test "GNU make's own failure line is an info about the makefile, which moves pass over, and with infos stopped at, M-g n visits the makefile"
  (compilation-errors-test:write-file! "proj/Makefile" "all:\n\tfalse\n\ttrue\n")
  (let ([b (compilation-errors-test:build! "*make*" '("a.c:2:9: error: c undeclared" "make: *** [Makefile:3: all] Error 1"))])
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) 1)
    (test-user:press! "M-n")
    (check-equal? '((compilation-errors:next-error "Past last error")) (test-runner:shown-reports-during (lambda () (test-user:press! "M-n"))))
    (check-equal? '("success" "Makefile") (assoc "success" (compilation-errors-test:faced (layout:selected-view))))
    (options:set! compilation-errors:skip-below (compilation-errors:severity info))
    (test-user:press! "M-n RET")
    (check-equal? '("Makefile" 3 0) (visited '("Makefile" 3 0)))
    (options:unset! compilation-errors:skip-below)
    (T)))

(test "with infos stopped at, M-n stops on a note; with warnings skipped too, it passes over the warning"
  (layout:select! bv)
  (layout:switch-to-buffer build)
  (options:set! compilation-errors:skip-below (compilation-errors:severity info))
  (views:set-point! bv (compilation-errors-test:find-text build "sub/b.c"))
  (test-user:press! "M-n")
  (check-equal? "a.c:1:5: note: declared here" (line-at bv))
  (options:set! compilation-errors:skip-below (compilation-errors:severity error))
  (views:set-point! bv 1)
  (test-user:press! "M-n M-n")
  (check-equal? "  File \"c.py\", line 3, in <module>" (line-at bv))
  (options:unset! compilation-errors:skip-below))

(test "Chez's places read as errors, its warnings as warnings, with the column from 1"
  (let ([b (compilation-errors-test:build! "*chez*"
             (list "Exception in car: 1 is not a pair at line 2, char 9 of a.c"
                   (string-append "Warning in compile: possible incorrect argument count in call (car) at line 3, char 1 of "
                                  (compilation-errors-test:home-path "proj/a.c"))))])
    (layout:switch-to-buffer b)
    (check-equal? '(("error" "a.c") ("warning" #t))
                  (map (lambda (f) (if (string=? (cadr f) "a.c") f (list (car f) (string=? (cadr f) (compilation-errors-test:home-path "proj/a.c")))))
                       (filter (lambda (f) (member (car f) '("error" "warning"))) (compilation-errors-test:faced (layout:selected-view)))))
    (views:set-point! (layout:selected-view) 1)
    (test-user:press! "M-n RET")
    (check-equal? '("a.c" 2 8) (visited '("a.c" 2 8)))
    (T)))

(test "make-pattern checks its arguments"
  (check-raises assertion-violation? (compilation-errors:make-pattern 'x 1 2 #f 'error))
  (check-raises assertion-violation? (compilation-errors:make-pattern "x" 0 2 #f 'error))
  (check-raises assertion-violation? (compilation-errors:make-pattern "x" 1 2 #f 'fatal)))

(test "an error whose file does not exist says so, and the next M-g n goes past it"
  (let ([b (compilation-errors-test:build! "*gone*" '("a.c:2:1: error: one" "gone.c:2:1: error: two" "sub/b.c:3:1: error: three"))])
    (layout:select! bv)
    (layout:switch-to-buffer (buffers:make "plain" "text\n"))
    (next-error:select-buffer b)
    (test-user:press! "C-u M-g n")
    (check-equal? '("a.c" 2 0) (visited '("a.c" 2 0)))
    (check-equal? (list (list 'compilation-errors:next-error-function
                              (string-append (compilation-errors-test:abbreviated "proj/gone.c") " does not exist")))
                  (test-runner:shown-reports-during (lambda () (test-user:press! "M-g n"))))
    (test-user:press! "M-g n")
    (check-equal? '("b.c" 3 0) (visited '("b.c" 3 0)))
    (T)))

(test "GCC's and Clang's include chains are infos about the including file, so M-n passes over them to the error in the header"
  (let ([b (compilation-errors-test:build! "*include*"
             '("In file included from a.c:3:" "                 from sub/b.c:1," "sub/b.c:3:5: error: x"))])
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) 1)
    (test-user:press! "M-n")
    (check-equal? "sub/b.c:3:5: error: x" (line-at (layout:selected-view)))
    (check-equal? '(("success" "a.c") ("success" "sub/b.c") ("error" "sub/b.c"))
                  (filter (lambda (f) (member (cadr f) '("a.c" "sub/b.c"))) (compilation-errors-test:faced (layout:selected-view))))))

(test "cargo's errors and warnings are read at their --> line, by their first word"
  (let ([b (compilation-errors-test:build! "*cargo*"
             '("error[E0425]: cannot find value `x`" "  --> a.c:2:9" "warning: unused" "  --> sub/b.c:4:1"))])
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) 1)
    (check-equal? '(("error" "a.c") ("warning" "sub/b.c"))
                  (filter (lambda (f) (member (cadr f) '("a.c" "sub/b.c"))) (compilation-errors-test:faced (layout:selected-view))))
    (test-user:press! "M-n RET")
    (check-equal? '("a.c" 2 8) (visited '("a.c" 2 8)))
    (T)))

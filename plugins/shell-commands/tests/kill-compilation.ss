(import (tuna) (test) (test-runner) (test-user) (buffers) (layout) (options) (files) (runs) (processes) (compilation-errors) (command-picker)
        (shell-commands) (shell-commands-test))

(define run shell-commands-test:run)

(define (compilation) (buffers:find "*compilation*"))

(advice-add! shell-commands:save-buffers (lambda (next) (void)))

(shell-commands-test:folder! "proj")
(shell-commands-test:folder! "other")
(shell-commands-test:write-file! "proj/a.txt" "a\n")
(shell-commands-test:write-file! "other/b.txt" "b\n")

(define a (files:visit "~/proj/a.txt"))
(define b (files:visit "~/other/b.txt"))

(define (going build)
  (test-runner:wait-until (lambda () (string=? (shell-commands-test:output build) "going\n"))))

(test "M-x kill-compilation in a file buffer stops the build going in *compilation*"
  (layout:switch-to-buffer a)
  (run shell-commands:compile "echo going; sleep 30")
  (going (compilation))
  (layout:switch-to-buffer a)
  (test-user:press! "M-x")
  (test-user:type! "shell-commands:kill-compilation")
  (test-user:press! "RET")
  (check-equal? 'stopped (runs:status (compilation))))

(test "in a build's buffer kill-compilation stops that build, whatever its name"
  (layout:switch-to-buffer a)
  (run shell-commands:compile "echo going; sleep 30")
  (let ([build (compilation)])
    (going build)
    (buffers:rename! build "*old build*")
    (layout:switch-to-buffer build)
    (run shell-commands:kill-compilation)
    (check-equal? 'stopped (runs:status build))
    (buffers:kill! build)))

(test "kill-compilation stops the build in the buffer compile-buffer-name names for the current buffer, so each project's own"
  (buffers:with-buffer b (options:set-local! shell-commands:compile-buffer-name (lambda () "*compilation other*")))
  (layout:switch-to-buffer a)
  (run shell-commands:compile "echo going; sleep 30")
  (layout:switch-to-buffer b)
  (run shell-commands:compile "echo going; sleep 30")
  (let ([proj-build (compilation)] [other-build (buffers:find "*compilation other*")])
    (going proj-build)
    (going other-build)
    (layout:switch-to-buffer b)
    (run shell-commands:kill-compilation)
    (check-equal? '(#f stopped) (list (runs:status proj-build) (runs:status other-build)))
    (layout:switch-to-buffer a)
    (run shell-commands:kill-compilation)
    (check-equal? 'stopped (runs:status proj-build))))

(test "kill-compilation says when the build has ended, and when no build's buffer has the name"
  (define (said) (test-runner:shown-reports-during (lambda () (run shell-commands:kill-compilation))))
  (layout:switch-to-buffer a)
  (check-equal? '((runs:stop "*compilation*'s run has ended")) (said))
  (buffers:kill! (compilation))
  (check-equal? '((shell-commands:kill-compilation "*compilation* holds no build")) (said))
  (let ([plain (buffers:make "*compilation*" "text\n")])
    (check-equal? '((shell-commands:kill-compilation "*compilation* holds no build")) (said))
    (buffers:kill! plain)))

(test "in the buffer of any run whose mode derives from compilation-errors:mode, kill-compilation stops that run"
  (let ([grep (runs:start-for-user "*grep*" "echo going; sleep 30" (processes:options [directory "~/proj"]) compilation-errors:mode)])
    (going grep)
    (layout:switch-to-buffer grep)
    (run shell-commands:kill-compilation)
    (check-equal? 'stopped (runs:status grep))))

(import (tuna) (test) (test-runner) (test-user) (buffers) (files) (layout) (views) (options)
        (git) (git-file) (git-blame) (git-status-test) (git-file-test) (git-test repositories))

(define git! git-test/repositories:git!)

(define (line-blames)
  (git-status-test:settle!)
  (test-user:settle)
  (map test-user:element-text (test-user:elements (git-status-test:drawn) "git-blame-line")))

(define (ends-with? s tail)
  (and (>= (string-length s) (string-length tail)) (string=? tail (substring s (- (string-length s) (string-length tail)) (string-length s)))))

(define buffer
  (begin
    (git! "" "init" "-q" "-b" "main" "lit")
    (git-test/repositories:write-file! "lit/f.dat" "one\ncafé au lait\nthree\n")
    (git! "lit" "add" "f.dat")
    (git! "lit" "commit" "-qm" "Adds café")
    (let ([b (files:visit-literally (git-test/repositories:path "lit/f.dat"))])
      (layout:switch-to-buffer b)
      b)))

(options:set! git-blame:line-mode #t)

(test "in a buffer read literally, an unchanged line holding bytes outside ASCII names its commit: the committed version is read literally too"
  (git-file-test:go-to-line! 2)
  (git-status-test:press! "C-e")
  (test-runner:wait-until (lambda () (pair? (line-blames))))
  (check (ends-with? (car (line-blames)) "• Adds café")))
